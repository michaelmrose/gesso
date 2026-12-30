"""Linux lifecycle for the local nREPL commands defined in bb.edn."""
import fcntl
import hashlib
import json
import os
from pathlib import Path
import secrets
import select
import signal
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


def manage(action, mode, spec):
    path = STATE / (mode + ".json")
    port = spec["port"]
    config = configuration(spec)
    label = f"{mode:8} {port}"
    record = json.loads(path.read_text()) if path.exists() else None
    if record and owned(record, mode):
        pid = record["pid"]
        if action in ("stop", "restart"):
            stop(record, mode)
            path.unlink()
            print(label, "stopped", pid)
            if action == "stop":
                return
        else:
            status = "running" if listening(pid, port) else "not listening"
            if record["config"] != config:
                status = "configuration changed"
            print(label, status, pid)
            if action != "status" and status != "running":
                raise RuntimeError(f"inspect log or run bb repl:restart {mode}")
            return

    if listening(None, port):
        print(label, "unmanaged listener, left untouched")
        if action in ("start", "restart"):
            raise RuntimeError("port occupied")
        return
    if action in ("status", "stop"):
        print(label, "stale record" if path.exists() else "stopped")
        return

    instance = secrets.token_hex(16)
    log = STATE / (mode + ".log")
    with log.open("w") as output:
        proc = subprocess.Popen(spec["command"], start_new_session=True,
                                env=dict(os.environ, GESSO_REPL_INSTANCE=instance),
                                stdin=subprocess.DEVNULL, stdout=output, stderr=subprocess.STDOUT)
    # Clojure CLI execs Java in place. Keep the record on timeout so a
    # slow dependency download can still be inspected and stopped.
    record = dict(identity(proc.pid), instance=instance, mode=mode, config=config)
    tmp = path.with_suffix(".tmp")
    tmp.write_text(json.dumps(record) + "\n")
    tmp.replace(path)
    deadline = time.monotonic() + 120
    while time.monotonic() < deadline:
        if proc.poll() is not None:
            path.unlink()
            raise RuntimeError(f"launcher exited {proc.returncode}, see {log}")
        if listening(proc.pid, port) and owned(record, mode):
            print(label, "started", proc.pid)
            return
        time.sleep(.25)
    raise RuntimeError(f"startup timed out, check {log} and bb repl:status")


def main(specs, action, *args):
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
                manage("start" if action == "all" else action, mode, specs[mode])
            except (OSError, RuntimeError, ValueError, KeyError, TypeError) as exc:
                print(f"{mode}: {exc}", file=sys.stderr)
                failed = True
    return int(failed)


if __name__ == "__main__":
    sys.exit(main(json.loads(sys.argv[1]), *sys.argv[2:]))
