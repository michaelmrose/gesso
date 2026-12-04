"""Selected closed-store custody observations (not a backup attestation)."""
import json
import os
import pathlib
import stat
import subprocess
import sys
import tempfile

from check_mapped_host_process_custody import require_private_owner


OBSERVER = r'''
import errno
import json
import os
import pathlib
import sys

control, namespace, directories, files = json.load(sys.stdin)
status = dict(line.split(":", 1) for line in
              pathlib.Path("/proc/self/status").read_text().splitlines() if ":" in line)
if (os.getresuid() != (65534,) * 3 or os.getresgid() != (65534,) * 3
        or os.getgroups() or status["NoNewPrivs"].strip() != "1"
        or any(int(status[key], 16) for key in
               ("CapInh", "CapPrm", "CapEff", "CapBnd", "CapAmb"))
        or str(pathlib.Path("/proc/self/ns/net").readlink()) != namespace):
    raise RuntimeError("Closed-store observer identity not confined")


def open_file(path, flags):
    os.close(os.open(path, flags | os.O_NOFOLLOW))


def create_file(directory):
    # Never truncate or remove existing provider files, even on unexpected access.
    path = os.path.join(directory, pathlib.Path(control).name + ".probe")
    fd = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_NOFOLLOW, 0o600)
    # Once creation succeeded, cleanup failure must never be mistaken for
    # permission refusal by the caller.
    try:
        os.close(fd)
        os.unlink(path)
    except OSError as exc:
        raise RuntimeError("Created unexpected probe; cleanup failed") from exc


def denied(action, *args):
    try:
        action(*args)
    except OSError as exc:
        if exc.errno not in (errno.EACCES, errno.EPERM):
            raise
    else:
        raise RuntimeError(f"Closed-store access unexpectedly allowed: {args}")


# Same APIs succeed in this observer's own directory. Missing files,
# read-only filesystems and arbitrary OS errors do not establish denial.
if os.listdir(control) != ["control"]:
    raise RuntimeError("Unexpected control directory")
for flags in (os.O_RDONLY, os.O_WRONLY):
    open_file(os.path.join(control, "control"), flags)
create_file(control)
for directory in directories:
    denied(os.listdir, directory)
    denied(create_file, directory)
for path in files:
    denied(open_file, path, os.O_RDONLY)
    denied(open_file, path, os.O_WRONLY)
print(f"PASS: closed-store DAC refused {len(directories)} directories and {len(files)} files", flush=True)
'''


def closed_store_identities(root):
    """Retain exact inode identities, including descendants of both stores."""
    require_private_owner(root, directory=True)
    result = {".": (root.stat().st_dev, root.stat().st_ino)}
    for role in ("log", "storage"):
        directory = root / role
        require_private_owner(directory, directory=True)
        for path in [directory, *sorted(directory.rglob("*"))]:
            info = path.lstat()
            require_private_owner(path, directory=stat.S_ISDIR(info.st_mode))
            result[str(path.relative_to(root))] = (info.st_dev, info.st_ino)
    return result


def observe_closed_store(root):
    """Exercise distinct-UID denial while no selected provider owns the store."""
    before = closed_store_identities(root)
    directories, files = [], []
    for relative in before:
        path = root / relative
        (directories if path.is_dir() else files).append(str(path))
    if not all(any(path.startswith(str(root / role) + os.sep) for path in files)
               for role in ("log", "storage")):
        raise RuntimeError("Closed-store probe requires actual log and storage files")
    with tempfile.TemporaryDirectory(prefix="gesso-closed-control-") as name:
        control = pathlib.Path(name)
        (control / "control").write_bytes(b"control")
        os.chown(control / "control", 65534, 65534)
        os.chown(control, 65534, 65534)
        namespace = str(pathlib.Path("/proc/self/ns/net").readlink())
        subprocess.run(
            ["setpriv", "--reuid", "65534", "--regid", "65534", "--clear-groups",
             "--bounding-set=-all", "--inh-caps=-all", "--ambient-caps=-all",
             "--no-new-privs", sys.executable, "-I", "-S", "-c", OBSERVER],
            input=json.dumps([name, namespace, directories, files]), text=True,
            check=True, timeout=15)
    if before != closed_store_identities(root):
        raise RuntimeError("Closed-store identities changed during observer")
    return before
