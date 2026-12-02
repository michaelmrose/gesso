#!/usr/bin/env python3
"""Trusted, single-threaded pre-exec check for the selected Linux experiment.

Not an attestation service: the interpreter, exec chain, environment, and
provisioned identities must already be trusted. The provider independently
checks its own post-exec descriptor inventory.
"""
import errno
import fcntl
import hashlib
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


def provision_launch(command):
    if not command or not Path(command[0]).is_absolute():
        raise ValueError("absolute executable required")
    path = str(Path(command[0]).resolve(strict=True))
    return [path, *command[1:]], executable_digest(path)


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
        if len(args) < 6:
            raise ValueError('missing launch arguments')
        stdin_identity = tuple(map(int, args[:2]))
        output_identity = tuple(map(int, args[2:4]))
        require_clean_launch(stdin_identity, output_identity)
        digest, command = args[4], args[5:]
        executable = Path(command[0])
        if not executable.is_absolute() or str(executable.resolve(strict=True)) != command[0]:
            raise ValueError("absolute canonical executable required")
        if executable_digest(executable) != digest:
            raise ValueError("executable digest mismatch")
        # Rebuild the environment after the provisioning shell, rather than
        # forwarding even its added variables. The trusted immutable path
        # assumption still covers the check-to-exec interval and dependencies.
        os.execve(command[0], command, SELECTED_ENV)
    except (OSError, ValueError) as exc:
        print(f'PREEXEC-REFUSED: {exc}', file=sys.stderr, flush=True)
        return 78


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
