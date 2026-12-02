#!/usr/bin/env python3
"""Trusted, single-threaded pre-exec check for the selected Linux experiment.

Not an attestation service: the interpreter, exec chain, environment, and
provisioned identities must already be trusted. The provider independently
checks its own post-exec descriptor inventory.
"""
import errno
import fcntl
import hashlib
import json
import os
from pathlib import Path
import stat
import sys


# Selected experiment environment: do not inherit JVM option injection,
# native loader overrides, or arbitrary executable lookup directories.
# This does not authenticate the launcher or the system utilities themselves.
SELECTED_ENV = {"PATH": "/usr/sbin:/usr/bin:/sbin:/bin",
                "LANG": "C.UTF-8", "TZ": "America/Los_Angeles"}


def executable_digest(path):
    with open(path, "rb") as executable:
        if not stat.S_ISREG(os.fstat(executable.fileno()).st_mode):
            raise ValueError("not a regular executable")
        return hashlib.file_digest(executable, "sha256").hexdigest()


def classpath_inventory(classpath):
    """Inventory explicit files and directory trees; no implicit path expansion."""
    for entry in classpath.split(os.pathsep):
        path = Path(entry)
        if not path.is_absolute() or str(path.resolve(strict=True)) != entry:
            raise ValueError("absolute canonical classpath entry required")
        if path.is_file():
            yield (entry, "file", executable_digest(path))
        elif path.is_dir():
            yield (entry, "directory")
            for root, directories, files in os.walk(path, onerror=lambda exc: (_ for _ in ()).throw(exc)):
                directories.sort()
                files.sort()
                for name in directories + files:
                    child = Path(root) / name
                    kind = child.lstat().st_mode
                    if stat.S_ISDIR(kind):
                        yield (str(child.relative_to(path)), "directory")
                    elif stat.S_ISREG(kind):
                        yield (str(child.relative_to(path)), "file", executable_digest(child))
                    else:
                        raise ValueError("unsupported classpath tree entry")
        else:
            raise ValueError("unsupported classpath entry")


MAPPED_MAIN = ["clojure.main", "-m", "gesso.assurance.reference-mapped-host-network-isolation"]


def selected_java_classpath(command):
    if (Path(command[0]).name != "java" or command[-3:] != MAPPED_MAIN
            or command.count("-cp") != 1 or command[-5] != "-cp"):
        raise ValueError("direct selected Java command required")
    # Only JVM options before the explicit classpath; no argfiles, agents,
    # alternate classpath/launch modes or other unreviewed options.
    allowed = {"-Xss2m", "--add-opens=java.base/java.nio=ALL-UNNAMED",
               "--enable-native-access=ALL-UNNAMED",
               "-Dio.netty.tryReflectionSetAccessible=true", "-Dio.netty.noUnsafe=false"}
    options = command[1:-5]
    if len(options) != len(set(options)) or set(options) - allowed:
        raise ValueError("unselected JVM option")
    return command[-4]


def launch_digest(command):
    digest = hashlib.sha256()
    def record(value):
        digest.update(json.dumps(value, ensure_ascii=True, separators=(",", ":")).encode("ascii") + b"\n")
    record(("gesso-selected-launch-v2", command, executable_digest(command[0])))
    if Path(command[0]).name == "java":
        for item in classpath_inventory(selected_java_classpath(command)):
            record(item)
    return digest.hexdigest()


def provision_launch(command):
    if not command or not Path(command[0]).is_absolute():
        raise ValueError("absolute executable required")
    path = str(Path(command[0]).resolve(strict=True))
    selected = [path, *command[1:]]
    return selected, launch_digest(selected)


def require_clean_launch(stdin_identity, output_identity):
    # listdir briefly opens its own procfs descriptor. It is closed when
    # listdir returns; only that absent entry may be ignored. This helper
    # must remain single-threaded, with no concurrent descriptor acquisition.
    for name in os.listdir('/proc/self/fd'):
        fd = int(name)
        if fd <= 2:
            continue
        try:
            os.fstat(fd)
        except OSError as exc:
            if exc.errno == errno.EBADF:
                continue
            raise
        raise ValueError('extra descriptor')
    for fd, identity, kind, access in (
            (0, stdin_identity, stat.S_IFCHR, os.O_RDONLY),
            (1, output_identity, stat.S_IFREG, os.O_WRONLY),
            (2, output_identity, stat.S_IFREG, os.O_WRONLY)):
        info = os.fstat(fd)
        flags = fcntl.fcntl(fd, fcntl.F_GETFL)
        if ((info.st_dev, info.st_ino) != identity
                or stat.S_IFMT(info.st_mode) != kind
                or flags & (os.O_ACCMODE | os.O_PATH) != access
                or (fd == 0 and info.st_rdev != os.makedev(1, 3))):
            raise ValueError('standard I/O mismatch')


def main(args):
    try:
        if len(args) < 7:
            raise ValueError('missing launch arguments')
        stdin_identity = tuple(map(int, args[:2]))
        output_identity = tuple(map(int, args[2:4]))
        require_clean_launch(stdin_identity, output_identity)
        digest, count, command = args[4], int(args[5]), args[6:]
        executable = Path(command[0])
        if not executable.is_absolute() or str(executable.resolve(strict=True)) != command[0]:
            raise ValueError("absolute canonical executable required")
        if not 1 <= count <= len(command):
            raise ValueError("invalid selected command length")
        # The mapped host appends six provisioned generation arguments after
        # its fixed main. Other direct guard tests have no dynamic suffix.
        suffix_count = 6 if executable.name == "java" else 0
        if len(command) != count + suffix_count:
            raise ValueError("unexpected launch arguments")
        if launch_digest(command[:count]) != digest:
            raise ValueError("launch digest mismatch")
        # Rebuild the environment after the provisioning shell, rather than
        # forwarding even its added variables. The trusted immutable path
        # assumption still covers the check-to-exec interval and dependencies.
        os.execve(command[0], command, SELECTED_ENV)
    except (OSError, ValueError) as exc:
        print(f'PREEXEC-REFUSED: {exc}', file=sys.stderr, flush=True)
        return 78


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
