#!/usr/bin/env python3
"""Trusted, single-threaded pre-exec check for the selected Linux experiment.

Not an attestation service: the interpreter, exec chain, environment, and
provisioned identities must already be trusted. The provider independently
checks its own post-exec descriptor inventory.
"""
import errno
import fcntl
import os
import stat
import sys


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
        if len(args) < 5:
            raise ValueError('missing launch arguments')
        stdin_identity = tuple(map(int, args[:2]))
        output_identity = tuple(map(int, args[2:4]))
        require_clean_launch(stdin_identity, output_identity)
        os.execvp(args[4], args[4:])
    except (OSError, ValueError) as exc:
        print(f'PREEXEC-REFUSED: {exc}', file=sys.stderr, flush=True)
        return 78


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
