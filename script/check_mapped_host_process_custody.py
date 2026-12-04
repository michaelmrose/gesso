"""Selected Linux DAC/process custody probe for the mapped-host experiment."""
import os
import pathlib
import stat
import subprocess
import sys
import tempfile
import time


# Dedicated experimental service identity, distinct from both launcher and
# adverse observer. The namespace maps the same non-root numeric identity.
SERVICE_ID = 65533
SERVICE_COMMAND = ["setpriv", "--reuid", str(SERVICE_ID), "--regid",
                   str(SERVICE_ID), "--clear-groups"]
DROP_PRIVILEGES = ["setpriv", "--bounding-set=-all", "--inh-caps=-all",
                   "--ambient-caps=-all", "--no-new-privs"]


def require_service_process(process):
    if process.poll() is not None:
        raise RuntimeError("Service process not live")
    status = dict(line.split(":", 1) for line in
                  pathlib.Path(f"/proc/{process.pid}/status").read_text().splitlines()
                  if ":" in line)
    if (status["Uid"].split() != [str(SERVICE_ID)] * 4
            or status["Gid"].split() != [str(SERVICE_ID)] * 4
            or status["Groups"].split() or status["NoNewPrivs"].strip() != "1"
            or any(int(status[key], 16) for key in
                   ("CapInh", "CapPrm", "CapEff", "CapBnd", "CapAmb"))):
        raise RuntimeError("Service identity or capability confinement not established")


def service_namespace(process):
    # Access to another UID's namespace handle can be denied even to the
    # launcher when it lacks CAP_SYS_PTRACE. Use the dedicated service UID.
    return subprocess.check_output(
        [*SERVICE_COMMAND, "readlink", f"/proc/{process.pid}/ns/net"],
        text=True, timeout=5).strip()


def require_private_owner(path, directory=False):
    info = path.lstat()
    if (info.st_uid != SERVICE_ID or info.st_gid != SERVICE_ID
            or (not stat.S_ISDIR(info.st_mode) if directory else
                not stat.S_ISREG(info.st_mode))
            or (stat.S_IMODE(info.st_mode) != 0o700 if directory else
                bool(stat.S_IMODE(info.st_mode) & 0o077))):
        raise RuntimeError(f"Unexpected service ownership/mode: {path}")


# Shared verbatim with the focused subprocess regression.
TCP_PROBE = '''
# Establish working TCP in this exact outside process before trying the
# private provider endpoint. The launcher separately exercises the same
# provider port before closing its outside listener. Timeouts and other
# network errors must not count as a refusal.
with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as listener:
    listener.bind(("127.0.0.1", 0))
    listener.listen(1)
    listener.settimeout(3)
    if listener.getsockname()[1] == provider_port:
        raise RuntimeError("TCP control accidentally occupied provider port")
    with socket.create_connection(listener.getsockname(), timeout=3) as client:
        with listener.accept()[0] as server:
            server.sendall(b"outside-tcp-control")
            with client.makefile("rb") as stream:
                if stream.read(19) != b"outside-tcp-control":
                    raise RuntimeError("Outside TCP positive control failed")
try:
    with socket.create_connection(("127.0.0.1", provider_port), timeout=3):
        raise RuntimeError("Outside observer reached provider TCP port")
except ConnectionRefusedError as e:
    if e.errno != errno.ECONNREFUSED:
        raise RuntimeError("Unexpected provider refusal") from e
    print("DENIED provider TCP port: connection refused", flush=True)
'''


# Run in a separate interpreter after dropping every capability and group.
OBSERVER = '''
import errno
import os
import pathlib
import socket
import sys

pid, control, ingress, log_file, storage_file, provider_port, outside = sys.argv[1:]
provider_port = int(provider_port)
status = dict(line.split(":", 1) for line in pathlib.Path("/proc/self/status").read_text().splitlines() if ":" in line)
if (os.getresuid() != (65534,) * 3 or os.getresgid() != (65534,) * 3
        or os.getgroups() or status["NoNewPrivs"].strip() != "1"
        or any(int(status[key], 16) for key in ("CapInh", "CapPrm", "CapEff", "CapBnd", "CapAmb"))):
    raise RuntimeError("Observer credentials not confined")
if str(pathlib.Path("/proc/self/ns/net").readlink()) != outside:
    raise RuntimeError("Observer not in provisioned outside namespace")

# Positive controls exercise the same open modes and process/namespace APIs.
with open(control, "rb") as f:
    if f.read() != b"control":
        raise RuntimeError("Control read failed")
fd = os.open(control, os.O_WRONLY)
os.close(fd)
os.kill(os.getpid(), 0)
fd = os.open("/proc/self/ns/net", os.O_RDONLY)
os.close(fd)

def denied(label, action):
    try:
        action()
    except OSError as e:
        if e.errno not in (errno.EACCES, errno.EPERM):
            raise RuntimeError(f"{label}: unexpected error {e}") from e
        print(f"DENIED {label}: errno {e.errno}", flush=True)
    else:
        raise RuntimeError(f"{label}: access unexpectedly allowed")

def open_file(path, flags):
    fd = os.open(path, flags)
    os.close(fd)

def join_namespace():
    fd = os.open(f"/proc/{pid}/ns/net", os.O_RDONLY)
    try:
        os.setns(fd, 0)
    finally:
        os.close(fd)

def connect_ingress():
    with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as client:
        client.settimeout(3)
        client.connect(ingress)

''' + TCP_PROBE + '''
denied("host process signal permission", lambda: os.kill(int(pid), 0))
denied("host network namespace entry", join_namespace)
denied("private HTTP socket", connect_ingress)
for label, path in (("persistent log", log_file), ("persistent storage", storage_file)):
    denied(label + " read", lambda: open_file(path, os.O_RDONLY))
    # Opening without truncation or writing tests permission non-destructively.
    denied(label + " write", lambda: open_file(path, os.O_WRONLY))
'''


def persistent_file(directory):
    if not directory.is_dir() or directory.is_symlink():
        raise RuntimeError(f"Missing actual persistent directory: {directory}")
    deadline = time.monotonic() + 5
    while time.monotonic() < deadline:
        for path in sorted(directory.rglob("*")):
            if stat.S_ISREG(path.lstat().st_mode):
                return path
        time.sleep(0.05)
    raise RuntimeError(f"No actual persistent file observed: {directory}")


def observe_custody(root, child, ingress, provider_port, outside):
    """Require a service-owned private tree and adverse observations by another UID."""
    if os.geteuid() != 0:
        raise RuntimeError("Custody experiment requires a privileged launcher")
    for directory in (root, root / "log", root / "storage"):
        require_private_owner(directory, directory=True)
    require_service_process(child)
    log_file = persistent_file(root / "log")
    storage_file = persistent_file(root / "storage")
    for path in (log_file, storage_file):
        require_private_owner(path)
    with tempfile.TemporaryDirectory(prefix="gesso-custody-control-") as directory:
        control = pathlib.Path(directory) / "control"
        control.write_bytes(b"control")
        os.chown(control, 65534, 65534)
        os.chown(directory, 65534, 65534)
        subprocess.run(
            ["setpriv", "--reuid", "65534", "--regid", "65534", "--clear-groups",
             "--bounding-set=-all", "--inh-caps=-all", "--ambient-caps=-all",
             "--no-new-privs", sys.executable, "-I", "-c", OBSERVER,
             str(child.pid), str(control), str(ingress), str(log_file), str(storage_file),
             str(provider_port), str(outside)],
            check=True, timeout=10)
    if child.poll() is not None:
        raise RuntimeError("Host stopped during custody probe")
