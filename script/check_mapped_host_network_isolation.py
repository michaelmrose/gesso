#!/usr/bin/env python3
"""Run the opt-in Linux mapped-host isolation probe with an exact JVM command.

Pass a Java/clojure.main -m gesso.assurance.reference-mapped-host-network-isolation
command (including the test and integration classpath). No privilege or network
namespace failure is treated as a skip or success. Requires nsenter and socat
for the fixed Unix-socket HTTP ingress experiment, and a privileged launcher
with setpriv for the distinct-UID custody probe.
"""
from contextlib import contextmanager
import http.client
import hashlib
import os
import pathlib
import signal
import shutil
import socket
import stat
import subprocess
import sys
import tempfile
import time

from exec_mapped_host import SELECTED_ENV, provision_launch, selected_java_classpath

from check_mapped_host_closed_store import closed_store_identities, observe_closed_store

from check_mapped_host_process_custody import (
    DROP_PRIVILEGES, SERVICE_COMMAND, SERVICE_ID, observe_custody,
    persistent_file, require_private_owner, require_service_process, service_namespace,
)


class UnixHTTPConnection(http.client.HTTPConnection):
    def __init__(self, path):
        super().__init__("localhost", timeout=5)
        self.path = str(path)

    def connect(self):
        self.sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        self.sock.settimeout(self.timeout)
        self.sock.connect(self.path)


def observe_http(path):
    client = UnixHTTPConnection(path)
    try:
        client.request("GET", "/", headers={"Connection": "close"})
        response = client.getresponse()
        if response.status != 200 or b'id="mapped-host-ingress-probe"' not in response.read():
            raise RuntimeError("External HTTP did not reach the mapped application")
    finally:
        client.close()


# A positive ingress probe from the outside namespace under the selected
# service identity, with no launcher privileges. This is an allowed HTTP
# read, not an assertion of business-operation authorization.
ALLOWED_HTTP = r"""
import http.client
import os
import pathlib
import socket
import sys

status = dict(line.split(":", 1) for line in
              pathlib.Path("/proc/self/status").read_text().splitlines()
              if ":" in line)
uid = int(sys.argv[2])
if (os.getresuid() != (uid,) * 3 or os.getresgid() != (uid,) * 3
        or os.getgroups() or status["NoNewPrivs"].strip() != "1"
        or any(int(status[key], 16) for key in
               ("CapInh", "CapPrm", "CapEff", "CapBnd", "CapAmb"))
        or str(pathlib.Path("/proc/self/ns/net").readlink()) != sys.argv[3]):
    raise RuntimeError("Unexpected permitted client identity or namespace")
with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as client:
    client.settimeout(5)
    client.connect(sys.argv[1])
    client.sendall(b"GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n")
    response = http.client.HTTPResponse(client)
    response.begin()
    if response.status != 200 or b'id="mapped-host-ingress-probe"' not in response.read():
        raise RuntimeError("Permitted client did not reach the mapped application")
"""


def observe_allowed_http(path, outside):
    subprocess.run([*SERVICE_COMMAND, *DROP_PRIVILEGES[1:], sys.executable,
                    "-I", "-S", "-c", ALLOWED_HTTP, str(path), str(SERVICE_ID), str(outside)],
                   check=True, timeout=10, env=SELECTED_ENV)


def require_active_ingress(child, relay, path, inside, identity):
    require_service_process(child)
    require_service_process(relay)
    if service_namespace(child) != inside or service_namespace(relay) != inside:
        raise RuntimeError("Host or relay left the selected namespace")
    info = path.lstat()
    if (not stat.S_ISSOCK(info.st_mode) or (info.st_dev, info.st_ino) != identity
            or stat.S_IMODE(info.st_mode) != 0o600
            or info.st_uid != SERVICE_ID or info.st_gid != SERVICE_ID):
        raise RuntimeError("Selected HTTP ingress identity or permissions changed")


def require_refused(port):
    try:
        with socket.create_connection(("127.0.0.1", port), timeout=5):
            raise RuntimeError("Outside client reached a provider-port listener")
    except ConnectionRefusedError:
        pass


def stop_relay(relay):
    # Kill the whole private relay process group, including any forked streams.
    try:
        os.killpg(relay.pid, signal.SIGTERM)
    except ProcessLookupError:
        pass
    try:
        relay.wait(timeout=5)
    except subprocess.TimeoutExpired:
        os.killpg(relay.pid, signal.SIGKILL)
        relay.wait(timeout=5)


@contextmanager
def outside_pipe():
    read_fd, write_fd = os.pipe()
    try:
        yield read_fd, write_fd
    finally:
        os.close(read_fd)
        os.close(write_fd)


@contextmanager
def protected_directory():
    with tempfile.TemporaryDirectory(prefix="gesso-inherited-directory-") as path:
        fd = os.open(path, os.O_RDONLY | os.O_DIRECTORY)
        try:
            yield path, fd
        finally:
            os.close(fd)


def run_generation(launch, root, mode, identity):
    command, launch_hash = launch
    selected_java_classpath(command)
    outside = pathlib.Path("/proc/self/ns/net").readlink()
    directory = str(root)
    # Provision once in the trusted launcher. Every generation receives the
    # original identity, never a freshly observed replacement as its authority.
    def signed_long(value):
        return value if value < 2**63 else value - 2**64
    identities_edn = "{" + " ".join(
        f":{role} [{signed_long(dev)} {signed_long(ino)}]"
        for role, (dev, ino, _, _) in zip(("root", "log", "storage"), identity)
    ) + "}"
    # Remove only the preceding generation's rendezvous artifacts, never
    # provider data. Do not chown retained data to manufacture ownership.
    for name in ("ready", "proceed", "passed", "refused", "root-observation", "http.sock", "namespace-ready"):
        (root / name).unlink(missing_ok=True)

    # A real outside listener holds the same endpoint while XTDB binds it
    # inside the new namespace. Demonstrate routing before closing it.
    with (socket.socket() as listener,
          outside_pipe() as pipe,
          open("/dev/zero", "rb") as device,
          protected_directory() as directory_handle,
          tempfile.NamedTemporaryFile(prefix="gesso-inherited-file-") as protected,
          open(protected.name, "rb") as protected_reader,
          (root / (mode + ".output.log")).open("wb") as selected_output,
          (root / (mode + ".alternate.log")).open("wb") as alternate_output):
        # The launcher provisions the expected null input and write-only log
        # identity before launching the child. Never adopt its observed FDs.
        def edn_identity(info):
            return f"[{signed_long(info.st_dev)} {signed_long(info.st_ino)}]"
        standard_io_edn = ("{:stdin " + edn_identity(os.stat("/dev/null"))
                           + " :output " + edn_identity(os.fstat(selected_output.fileno())) + "}")
        actual_output = alternate_output if mode in ("wrong-output", "launcher-wrong-output") else selected_output
        # Only the independent provider-negative controls bypass the trusted
        # pre-exec guard. Normal selected generations must pass both boundaries.
        guarded = mode in ("fresh", "retained", "incompatible", "replaced-directory",
                           "launcher-inherited-read-file", "launcher-wrong-output")
        null_info = os.stat("/dev/null")
        output_info = os.fstat(selected_output.fileno())
        launch_command = ([sys.executable, "-I", "-S",
                           str(pathlib.Path(__file__).with_name("exec_mapped_host.py").resolve()),
                           *map(str, (null_info.st_dev, null_info.st_ino,
                                      output_info.st_dev, output_info.st_ino)), launch_hash, str(len(command)), *command]
                          if guarded else command)
        # A root-owned 0600 regular file outside the private service tree.
        # The service cannot acquire it by pathname; only the adverse
        # launch receives the already-open read/write file description.
        protected.write(b"protected-control")
        protected.flush()
        if mode == "inherited-file":
            subprocess.run([*SERVICE_COMMAND, "test", "!", "-w", protected.name],
                           check=True, timeout=5)
        if mode in ("inherited-read-file", "launcher-inherited-read-file"):
            subprocess.run([*SERVICE_COMMAND, "test", "!", "-r", protected.name],
                           check=True, timeout=5)
        if mode == "inherited-directory":
            subprocess.run([*SERVICE_COMMAND, "test", "!", "-x", directory_handle[0]],
                           check=True, timeout=5)
        listener.bind(("127.0.0.1", 0))
        listener.listen(1)
        listener.settimeout(5)
        port = listener.getsockname()[1]
        # Actual adverse launch: all other service setup remains identical,
        # but no-new-privs is deliberately absent. No provider may be acquired.
        privileges = ([arg for arg in DROP_PRIVILEGES if arg != "--no-new-privs"]
                      if mode == "unconfined" else DROP_PRIVILEGES)
        # Deliberately leave both veth devices DOWN and unaddressed. The
        # actual kernel inventory must still cause refusal. Separately test
        # a namespace with only lo but without bringing it up.
        setup = "umask 077; "
        if mode != "down-loopback":
            setup += "ip link set lo up; "
        if mode == "extra-interface":
            setup += "ip link add gesso-test type veth peer name gesso-peer; "
        setup += 'exec "$@"'
        child = subprocess.Popen(
            [*SERVICE_COMMAND, "unshare", "--user", "--map-current-user", "--keep-caps",
             "--net", "--", "sh", "-ec", setup,
             "isolation-child", *privileges, "sh", "-ec",
             ': > "$1/namespace-ready"; shift; IFS= read -r expected; exec </dev/null; exec "$@" "$expected"',
             "namespace-handshake", directory, *launch_command, directory, str(port), mode, identities_edn, standard_io_edn],
            stdin=subprocess.PIPE, stdout=actual_output, stderr=subprocess.STDOUT,
            env=SELECTED_ENV,
            # Deliberately retain a real listener from the outside namespace
            # or the protected file only in the relevant adverse launch.
            # Normal launches close extra FDs.
            close_fds=True, pass_fds=((listener.fileno(),) if mode == "inherited-socket"
                                      else (protected.fileno(),) if mode == "inherited-file"
                                      else (protected_reader.fileno(),) if mode in ("inherited-read-file", "launcher-inherited-read-file")
                                      else (pipe[1],) if mode == "inherited-pipe"
                                      else (device.fileno(),) if mode == "inherited-device"
                                      else (directory_handle[1],) if mode == "inherited-directory" else ()))
        relay = None
        try:
            # The launcher observes the prepared child before JVM execution
            # and supplies the expected identity via a one-shot private pipe.
            deadline = time.monotonic() + 10
            while not (root / "namespace-ready").is_file():
                if child.poll() is not None or time.monotonic() >= deadline:
                    raise RuntimeError("Namespace setup did not become ready")
                time.sleep(0.05)
            provisioned = service_namespace(child)
            if provisioned == str(outside) or not provisioned.startswith("net:["):
                raise RuntimeError("No private namespace at provisioning")
            if mode == "inherited-socket":
                # Verify the prepared process really holds the same kernel
                # socket, not merely a descriptor with the same number.
                fd = listener.fileno()
                inherited = subprocess.check_output(
                    [*SERVICE_COMMAND, "readlink", f"/proc/{child.pid}/fd/{fd}"],
                    text=True, timeout=5).strip()
                if inherited != str(pathlib.Path(f"/proc/self/fd/{fd}").readlink()):
                    raise RuntimeError("Outside socket not inherited")
            if mode in ("inherited-file", "inherited-read-file", "launcher-inherited-read-file"):
                fd = protected.fileno() if mode == "inherited-file" else protected_reader.fileno()
                inherited = subprocess.check_output(
                    [*SERVICE_COMMAND, "readlink", f"/proc/{child.pid}/fd/{fd}"],
                    text=True, timeout=5).strip()
                if inherited != protected.name:
                    raise RuntimeError("Protected file not inherited")
                if mode in ("inherited-read-file", "launcher-inherited-read-file"):
                    info = subprocess.check_output(
                        [*SERVICE_COMMAND, "cat", f"/proc/{child.pid}/fdinfo/{fd}"],
                        text=True, timeout=5)
                    flags = [line.split(":", 1)[1].strip() for line in info.splitlines()
                             if line.startswith("flags:")]
                    if len(flags) != 1 or int(flags[0], 8) & (os.O_ACCMODE | os.O_PATH):
                        raise RuntimeError("Protected inherited file is not read-only")
            if mode in ("inherited-pipe", "inherited-device"):
                fd = pipe[1] if mode == "inherited-pipe" else device.fileno()
                inherited = subprocess.check_output(
                    [*SERVICE_COMMAND, "readlink", f"/proc/{child.pid}/fd/{fd}"],
                    text=True, timeout=5).strip()
                if inherited != str(pathlib.Path(f"/proc/self/fd/{fd}").readlink()):
                    raise RuntimeError("Outside special handle not inherited")
            if mode == "inherited-directory":
                inherited = subprocess.check_output(
                    [*SERVICE_COMMAND, "readlink", f"/proc/{child.pid}/fd/{directory_handle[1]}"],
                    text=True, timeout=5).strip()
                if inherited != directory_handle[0]:
                    raise RuntimeError("Protected directory not inherited")
            expected_namespace = str(outside) if mode == "wrong-namespace" else provisioned
            child.stdin.write((expected_namespace + "\n").encode("ascii"))
            child.stdin.close()
            if mode in ("launcher-inherited-read-file", "launcher-wrong-output"):
                reason = ("extra descriptor" if mode == "launcher-inherited-read-file"
                          else "standard I/O mismatch")
                if child.wait(timeout=15) != 78:
                    raise RuntimeError("Trusted pre-exec guard did not refuse launch")
                if (f"PREEXEC-REFUSED: {reason}" not in pathlib.Path(actual_output.name).read_text()
                        or any((root / name).exists() for name in ("ready", "passed", "refused", "root-observation"))):
                    raise RuntimeError("Missing pre-exec refusal or unexpected JVM evidence")
                protected.seek(0)
                if protected.read() != b"protected-control":
                    raise RuntimeError("Protected file changed")
                print(f"PASS: {mode} refused before JVM execution: {reason}", flush=True)
                return None
            if mode in ("unconfined", "wrong-namespace", "extra-interface", "down-loopback", "inherited-socket", "inherited-file", "inherited-read-file", "inherited-pipe", "inherited-device", "inherited-directory", "wrong-output", "incompatible", "replaced-directory"):
                expected = {"unconfined": "local-custody-confinement-mismatch",
                            "wrong-namespace": "local-custody-network-namespace-mismatch",
                            "extra-interface": "local-custody-network-topology-mismatch",
                            "down-loopback": "local-custody-network-topology-mismatch",
                            "inherited-socket": "local-custody-open-socket",
                            "inherited-file": "local-custody-extra-writable-file",
                            "inherited-read-file": "local-custody-extra-regular-file-authority",
                            "inherited-pipe": "local-custody-extra-special-handle",
                            "inherited-device": "local-custody-extra-special-handle",
                            "inherited-directory": "local-custody-extra-directory-handle",
                            "wrong-output": "local-custody-standard-io-mismatch",
                            "incompatible": "initialization-evidence-mismatch",
                            "replaced-directory": "local-custody-directory-identity-mismatch"}[mode]
                if child.wait(timeout=90) != 0:
                    raise RuntimeError(f"{mode} startup probe failed")
                if ((root / "refused").read_text() != expected
                        or (root / "ready").exists() or (root / "passed").exists()):
                    raise RuntimeError(f"{mode} startup was not refused before admission")
                if mode in ("inherited-file", "inherited-read-file"):
                    protected.seek(0)
                    if protected.read() != b"protected-control":
                        raise RuntimeError("Protected file changed")
                print(f"PASS: {mode} startup refused: {expected}", flush=True)
                return None
            deadline = time.monotonic() + 90
            while not (root / "ready").is_file():
                if child.poll() is not None or time.monotonic() >= deadline:
                    raise RuntimeError("Mapped host did not become ready")
                time.sleep(0.05)
            inside, http_port_text = (root / "ready").read_text().splitlines()
            http_port = int(http_port_text)
            if not 0 < http_port <= 65535 or http_port == port:
                raise RuntimeError("Invalid fixed HTTP target")
            require_service_process(child)
            if service_namespace(child) != inside or provisioned != inside:
                raise RuntimeError("Host namespace observation mismatch")
            if str(outside) == inside or not inside.startswith("net:["):
                raise RuntimeError("No distinct network namespace observed")
            with socket.create_connection(("127.0.0.1", port), timeout=5) as client:
                with listener.accept()[0] as server:
                    server.sendall(b"outside-control")
                    if client.makefile("rb").read(15) != b"outside-control":
                        raise RuntimeError("Outside positive control failed")
            listener.close()
            if child.poll() is not None:
                raise RuntimeError("Mapped host stopped before adverse probe")
            require_refused(port)
            # The harness joins the selected namespace only to launch a relay.
            # No TCP interface is added; filesystem Unix sockets cross netns.
            # The backend is the host's fixed HTTP port, not a client-selected
            # destination or a general namespace tunnel.
            path = root / "http.sock"
            relay = subprocess.Popen(
                [*SERVICE_COMMAND, "nsenter", "--target", str(child.pid), "--user", "--net",
                 "--preserve-credentials", "--keep-caps", "--", *DROP_PRIVILEGES,
                 "socat", f"UNIX-LISTEN:{path},mode=0600,fork",
                 f"TCP4:127.0.0.1:{http_port}"],
                stdout=selected_output, stderr=subprocess.STDOUT, start_new_session=True,
                env=SELECTED_ENV)
            deadline = time.monotonic() + 5
            while not path.is_socket():
                if relay.poll() is not None or time.monotonic() >= deadline:
                    raise RuntimeError("Fixed HTTP ingress did not become ready")
                time.sleep(0.05)
            if (path.stat().st_mode & 0o777 != 0o600
                    or path.stat().st_uid != SERVICE_ID or path.stat().st_gid != SERVICE_ID):
                raise RuntimeError("Unexpected HTTP socket ownership or permissions")
            info = path.lstat()
            ingress_identity = (info.st_dev, info.st_ino)
            require_active_ingress(child, relay, path, inside, ingress_identity)
            observe_allowed_http(path, outside)
            require_refused(port)
            observe_custody(root, child, path, port, outside)
            observe_allowed_http(path, outside)
            require_refused(port)
            require_active_ingress(child, relay, path, inside, ingress_identity)
            stop_relay(relay)
            relay = None
            # A stopped relay must no longer accept requests (the socket
            # pathname may have been removed by socat on shutdown).
            try:
                observe_http(path)
                raise RuntimeError("Stopped relay still serves HTTP")
            except (FileNotFoundError, ConnectionRefusedError):
                pass
            (root / "proceed.tmp").write_text("outside-refused")
            (root / "proceed.tmp").replace(root / "proceed")
            if child.wait(timeout=45) != 0:
                raise RuntimeError("Mapped host failed its final observation or shutdown")
            if (root / "passed").read_text() != "mapped-host-state-unchanged":
                raise RuntimeError("No final mapped-host observation")
            for name in ("log", "storage"):
                require_private_owner(root / name, directory=True)
                require_private_owner(persistent_file(root / name))
            print("PASS: non-root capability-free host and relay, retained service-owned files,"
                  " distinct namespaces, same-port outside control, outside connection refused,"
                  " fixed Unix-socket HTTP ingress and retirement, distinct-UID custody and provider TCP refusal, mapped HTTP/read/history"
                  " unchanged and host stopped", flush=True)
            return (root / "root-observation").read_bytes()
        finally:
            if relay is not None:
                stop_relay(relay)
            if child.poll() is None:
                child.kill()
                child.wait(timeout=10)
            print(pathlib.Path(actual_output.name).read_text(errors="replace"), end="")


def directory_identity(root):
    identities = []
    for path in (root, root / "log", root / "storage"):
        require_private_owner(path, directory=True)
        info = path.lstat()
        identities.append((info.st_dev, info.st_ino, info.st_uid, info.st_gid))
    return identities


def closed_inventory(directory):
    """Observe the closed fixture, not an authenticated backup manifest."""
    result = {}
    for path in [directory, *sorted(directory.rglob("*"))]:
        info = path.lstat()
        kind = stat.S_IFMT(info.st_mode)
        if kind not in (stat.S_IFDIR, stat.S_IFREG):
            raise RuntimeError(f"Unsupported closed-store entry: {path}")
        content = None
        if kind == stat.S_IFREG:
            with path.open("rb") as stream:
                content = hashlib.file_digest(stream, "sha256").hexdigest()
        result[str(path.relative_to(directory))] = (
            info.st_uid, info.st_gid, info.st_mode, content)
    return result


def refuse_replacement(launch, root, identity, role):
    # Only after the owner and relay have stopped. Preserve the original
    # directory itself, not merely its bytes; never re-provision its identity.
    path = root / role
    saved = root / (role + ".original")
    if role not in ("log", "storage") or saved.exists():
        raise RuntimeError("Invalid replacement experiment")
    original_identities = closed_store_identities(root)
    original = closed_inventory(path)
    other = root / ("storage" if role == "log" else "log")
    other_before = closed_inventory(other)
    path.rename(saved)
    try:
        subprocess.run([*SERVICE_COMMAND, "cp", "-a", "--", str(saved), str(path)],
                       check=True, timeout=30)
        observed = directory_identity(root)
        index = 1 if role == "log" else 2
        if (observed[index] == identity[index]
                or any(a != b for n, (a, b) in enumerate(zip(observed, identity)) if n != index)
                or original != closed_inventory(path)):
            raise RuntimeError("Replacement is not a content-matched distinct directory")
        run_generation(launch, root, "replaced-directory", identity)
        if (observed != directory_identity(root) or original != closed_inventory(path)
                or original != closed_inventory(saved) or other_before != closed_inventory(other)):
            raise RuntimeError("Refused startup modified the closed store")
    finally:
        if path.exists():
            shutil.rmtree(path)
        saved.rename(path)
    if (identity != directory_identity(root) or original != closed_inventory(path)
            or original_identities != closed_store_identities(root)
            or other_before != closed_inventory(other)):
        raise RuntimeError("Original directory custody was not restored")
    print(f"PASS: copied {role} refused, original directory restored unchanged", flush=True)


def qualify_closed_store(launch, root, identity):
    # The privileged launcher and dedicated service UID remain trusted.
    # This experiment does not exclude root, alternate mounts or another
    # process acting as the service UID, nor establish continuous custody.
    inventory = {role: closed_inventory(root / role) for role in ("log", "storage")}
    before = observe_closed_store(root)
    for role in ("log", "storage"):
        refuse_replacement(launch, root, identity, role)
    if (before != observe_closed_store(root)
            or inventory != {role: closed_inventory(root / role) for role in inventory}):
        raise RuntimeError("Restored closed store differs from original")
    print("PASS: selected closed-store custody and exact original identities restored", flush=True)


def run(command):
    if not command:
        raise ValueError("Supply the mapped-host JVM command")
    if os.geteuid() != 0:
        raise RuntimeError("Isolation experiment requires a privileged launcher")
    launch = provision_launch(command)
    outside = pathlib.Path("/proc/self/ns/net").readlink()
    with tempfile.TemporaryDirectory(prefix="gesso-netns-") as directory:
        root = pathlib.Path(directory)
        # Give the actual local provider directories private permissions before
        # acquisition rather than relying on its file creation defaults.
        for name in ("log", "storage"):
            (root / name).mkdir(mode=0o700)
        for path in (root, root / "log", root / "storage"):
            os.chown(path, SERVICE_ID, SERVICE_ID)
            path.chmod(0o700)
            require_private_owner(path, directory=True)
        identity = directory_identity(root)
        for mode in ("unconfined", "wrong-namespace", "extra-interface", "down-loopback", "inherited-socket", "inherited-file", "inherited-read-file", "inherited-pipe", "inherited-device", "inherited-directory", "wrong-output", "launcher-inherited-read-file", "launcher-wrong-output"):
            run_generation(launch, root, mode, identity)
            if identity != directory_identity(root) or any(
                    any((root / name).iterdir()) for name in ("log", "storage")):
                raise RuntimeError(f"{mode} startup touched provider directories")
        first = run_generation(launch, root, "fresh", identity)
        if not first or identity != directory_identity(root):
            raise RuntimeError("Fresh generation did not retain database directories")
        run_generation(launch, root, "incompatible", identity)
        if identity != directory_identity(root):
            raise RuntimeError("Incompatible generation replaced database directories")
        qualify_closed_store(launch, root, identity)
        second = run_generation(launch, root, "retained", identity)
        if first != second or identity != directory_identity(root):
            raise RuntimeError("Retained generation changed initialization root or custody")
        print("PASS: retained database directories and exact initialization root across startups",
              flush=True)


if __name__ == "__main__":
    run(sys.argv[1:])
