"""Linux lifecycle for the local nREPL commands defined in bb.edn."""
import errno
import fcntl
import hashlib
import json
import os
from pathlib import Path
import secrets
import select
import signal
import socket
import subprocess
import sys
import time

STATE = Path(".gesso-repl")


def configuration(spec):
    branch = subprocess.run(["git", "rev-parse", "--abbrev-ref", "HEAD"],
                            capture_output=True, text=True).stdout.strip()
    if branch == "HEAD":
        branch = subprocess.check_output(["git", "rev-parse", "HEAD"], text=True).strip()
    return dict(spec, branch=branch, java_home=os.getenv("JAVA_HOME"),
                deps=hashlib.sha256(Path("deps.edn").read_bytes()).hexdigest())


def identity(pid):
    proc = Path("/proc") / str(pid)
    fields = (proc / "stat").read_text().rsplit(")", 1)[1].split()
    if fields[0] == "Z":
        raise ProcessLookupError()
    return dict(pid=pid, start=fields[19], cwd=os.readlink(proc / "cwd"))


def owned(record, mode):
    pid = record["pid"]
    try:
        current = identity(pid)
        if (record["mode"] != mode or current["cwd"] != str(Path.cwd())
                or any(current[k] != record[k] for k in current)):
            return False
        marker = ("GESSO_REPL_INSTANCE=" + record["instance"]).encode()
        return marker in Path(f"/proc/{pid}/environ").read_bytes().split(b"\0")
    except (FileNotFoundError, ProcessLookupError):
        return False


def listening(pid, port):
    # Match the listening socket itself. A successful TCP connect alone
    # could belong to another JVM that won the race to bind the port.
    inodes = set()
    for table in (Path("/proc/net/tcp"), Path("/proc/net/tcp6")):
        if table.exists():
            for line in table.read_text().splitlines()[1:]:
                fields = line.split()
                if fields[3] == "0A" and int(fields[1].split(":")[1], 16) == port:
                    inodes.add("socket:[" + fields[9] + "]")
    if pid is None:
        return bool(inodes)
    for fd in Path(f"/proc/{pid}/fd").iterdir():
        try:
            if os.readlink(fd) in inodes:
                return True
        except FileNotFoundError:
            continue
    return False


def stop(record, mode):
    # Pin the process before the final identity check, avoiding PID reuse
    # between the check and SIGTERM. Never signal by port or process group.
    fd = os.pidfd_open(record["pid"])
    try:
        if not owned(record, mode):
            raise RuntimeError("process identity changed, refusing stop")
        waiter = select.poll()
        waiter.register(fd, select.POLLIN)
        signal.pidfd_send_signal(fd, signal.SIGTERM)
        if not waiter.poll(15000):
            raise RuntimeError("still running after SIGTERM, inspect before retrying")
    finally:
        os.close(fd)


def candidates(preferred, previous):
    ports = range(preferred, 32768, 100)
    if previous in ports:
        yield previous
    for port in ports:
        if port != previous:
            yield port


def manage(action, mode, spec, structured):
    def report(status, port=None, pid=None):
        if not structured:
            label = f"{mode:8} {port if port is not None else preferred}"
            message = status.replace("-", " ")
            if status == "unmanaged-listener":
                message += ", left untouched"
            print(label, message, *([pid] if pid is not None else []))
        state = "running" if status == "started" else status
        # Expose a connectable endpoint only after ownership and socket checks.
        return result(mode, preferred, state, port if state == "running" else None,
                      pid if state != "stopped" else None,
                      status == "running" and action == "start")

    path = STATE / (mode + ".json")
    preferred = spec["port"]
    config = configuration(spec)
    record = json.loads(path.read_text()) if path.exists() else None
    port = preferred
    if record and owned(record, mode):
        # Older records only have the fixed port in their launch configuration.
        port = record.get("port", record["config"]["port"])
        pid = record["pid"]
        if action in ("stop", "restart"):
            stop(record, mode)
            path.unlink()
            stopped = report("stopped", port, pid)
            if action == "stop":
                return stopped
        else:
            status = "running" if listening(pid, port) else "not-listening"
            if record["config"] != config:
                status = "configuration-changed"
            row = report(status, port, pid)
            if action != "status" and status != "running":
                raise RuntimeError(f"inspect log or run bb repl:restart {mode}")
            return row

    if action in ("status", "stop"):
        status = "stale-record" if path.exists() else "stopped"
        if listening(None, preferred):
            status = "unmanaged-listener"
        return report(status)

    # Hold a per-user reservation across JVM startup in competing checkouts.
    locks = Path(os.getenv("XDG_CACHE_HOME") or Path.home() / ".cache") / "gesso/repl"
    locks.mkdir(parents=True, exist_ok=True, mode=0o700)
    for candidate in candidates(preferred, port):
        with (locks / f"{candidate}.lock").open("a") as reservation:
            try:
                fcntl.flock(reservation, fcntl.LOCK_EX | fcntl.LOCK_NB)
            except BlockingIOError:
                continue
            try:
                with socket.socket() as probe:
                    probe.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
                    probe.bind(("127.0.0.1", candidate))
                    probe.listen()
            except OSError as exc:
                if exc.errno == errno.EADDRINUSE:
                    continue
                raise
            pid = launch(path, mode, candidate, config)
            if pid is not None:
                return report("started", candidate, pid)
    raise RuntimeError(f"no available port from {preferred} in steps of 100 below 32768")


def launch(path, mode, port, config):
    command = [arg.replace("__GESSO_PORT__", str(port)) for arg in config["command"]]
    instance = secrets.token_hex(16)
    log = STATE / (mode + ".log")
    with log.open("w") as output:
        proc = subprocess.Popen(command, start_new_session=True,
                                env=dict(os.environ, GESSO_REPL_INSTANCE=instance),
                                stdin=subprocess.DEVNULL, stdout=output, stderr=subprocess.STDOUT)
    # Clojure CLI execs Java in place. Keep the record on timeout so a
    # slow dependency download can still be inspected and stopped.
    record = dict(identity(proc.pid), instance=instance, mode=mode, port=port, config=config)
    tmp = path.with_suffix(".tmp")
    tmp.write_text(json.dumps(record) + "\n")
    tmp.replace(path)
    deadline = time.monotonic() + 120
    while time.monotonic() < deadline:
        if proc.poll() is not None:
            path.unlink()
            # An unrelated service can still win after the probe closes.
            if listening(None, port) and "Address already in use" in log.read_text(errors="replace"):
                return None
            raise RuntimeError(f"launcher exited {proc.returncode}, see {log}")
        if listening(proc.pid, port) and owned(record, mode):
            return proc.pid
        time.sleep(.25)
    raise RuntimeError(f"startup timed out, check {log} and bb repl:status")


def result(mode, preferred, status, port=None, pid=None, reused=False):
    # Only launcher-defined keywords, integers and booleans enter stdout.
    return (f"{{:mode :{mode} :status :{status} :port {port or 'nil'} "
            f":preferred-port {preferred} :pid {pid or 'nil'} "
            f":reused? {'true' if reused else 'false'}}}")


def main(specs, action, *args):
    structured = "--edn" in args
    if structured:
        args = list(args)
        args.remove("--edn")
    rows = []
    if action not in ("all", "status", "start", "stop", "restart"):
        raise SystemExit("Unknown nREPL action")
    default = "all" if action in ("all", "status") else "jvm"
    target = args[0] if args else default
    if (len(args) > 1 or (args and default == "all")
            or (target not in specs and target != "all")):
        raise SystemExit("Expected one mode or all. See bb repl --help")
    if not hasattr(os, "pidfd_open") or not hasattr(signal, "pidfd_send_signal"):
        raise SystemExit("Managed REPLs require Linux pidfds and Python 3.9+. Use bb repl for foreground.")
    STATE.mkdir(mode=0o700, exist_ok=True)
    failed = False
    with (STATE / "lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        for mode in (specs if target == "all" else [target]):
            try:
                rows.append(manage("start" if action == "all" else action, mode, specs[mode], structured))
            except (OSError, RuntimeError, ValueError, KeyError, TypeError) as exc:
                print(f"{mode}: {exc}", file=sys.stderr)
                rows.append(result(mode, specs[mode]["port"], "error"))
                failed = True
    if structured:
        print("[" + " ".join(rows) + "]" if target == "all" else rows[0])
    return int(failed)


if __name__ == "__main__":
    sys.exit(main(json.loads(sys.argv[1]), *sys.argv[2:]))
