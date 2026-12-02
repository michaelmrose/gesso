"""Selected Linux DAC/process custody probe for the mapped-host experiment."""
import os
import pathlib
import stat
import subprocess
import sys
import tempfile
import time


# Run in a separate interpreter after dropping every capability and group.
OBSERVER = '''
import errno
import os
import pathlib
import socket
import sys

pid, control, ingress, log_file, storage_file = sys.argv[1:]
status = dict(line.split(":", 1) for line in pathlib.Path("/proc/self/status").read_text().splitlines() if ":" in line)
if (os.getresuid() != (65534,) * 3 or os.getresgid() != (65534,) * 3
        or os.getgroups() or status["NoNewPrivs"].strip() != "1"
        or any(int(status[key], 16) for key in ("CapInh", "CapPrm", "CapEff", "CapBnd", "CapAmb"))):
    raise RuntimeError("Observer credentials not confined")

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


def observe_custody(root, child, ingress):
    """Require a root-owned private tree and adverse observations by another UID."""
    if os.geteuid() != 0:
        raise RuntimeError("Custody experiment requires a privileged launcher")
    for directory in (root, root / "log", root / "storage"):
        info = directory.lstat()
        if (not stat.S_ISDIR(info.st_mode) or info.st_uid != 0
                or stat.S_IMODE(info.st_mode) != 0o700):
            raise RuntimeError(f"Unexpected private directory ownership/mode: {directory}")
    if child.poll() is not None:
        raise RuntimeError("Host not live for custody probe")
    status = pathlib.Path(f"/proc/{child.pid}/status").read_text()
    if not any(line.split()[1:] == ["0"] * 4 for line in status.splitlines() if line.startswith("Uid:")):
        raise RuntimeError("Unexpected host process UID")
    log_file = persistent_file(root / "log")
    storage_file = persistent_file(root / "storage")
    with tempfile.TemporaryDirectory(prefix="gesso-custody-control-") as directory:
        control = pathlib.Path(directory) / "control"
        control.write_bytes(b"control")
        os.chown(control, 65534, 65534)
        os.chown(directory, 65534, 65534)
        subprocess.run(
            ["setpriv", "--reuid", "65534", "--regid", "65534", "--clear-groups",
             "--bounding-set=-all", "--inh-caps=-all", "--ambient-caps=-all",
             "--no-new-privs", sys.executable, "-I", "-c", OBSERVER,
             str(child.pid), str(control), str(ingress), str(log_file), str(storage_file)],
            check=True, timeout=10)
    if child.poll() is not None:
        raise RuntimeError("Host stopped during custody probe")
