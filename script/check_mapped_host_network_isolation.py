#!/usr/bin/env python3
"""Run the opt-in Linux mapped-host isolation probe with an exact JVM command.

Pass a Java/clojure.main -m gesso.assurance.reference-mapped-host-network-isolation
command (including the test and integration classpath). No privilege or network
namespace failure is treated as a skip or success.
"""
import pathlib
import socket
import subprocess
import sys
import tempfile
import time


def run(command):
    if not command:
        raise ValueError("Supply the mapped-host JVM command")
    outside = pathlib.Path("/proc/self/ns/net").readlink()
    with tempfile.TemporaryDirectory(prefix="gesso-netns-") as directory:
        root = pathlib.Path(directory)
        # A real outside listener holds the same endpoint while XTDB binds it
        # inside the new namespace. Demonstrate routing before closing it.
        with socket.socket() as listener, (root / "child.log").open("w+") as log:
            listener.bind(("127.0.0.1", 0))
            listener.listen(1)
            listener.settimeout(5)
            port = listener.getsockname()[1]
            child = subprocess.Popen(
                ["unshare", "--user", "--map-root-user", "--net", "--",
                 "sh", "-ec", 'ip link set lo up; exec "$@"', "isolation-child",
                 *command, directory, str(port)], stdout=log, stderr=subprocess.STDOUT)
            try:
                deadline = time.monotonic() + 90
                while not (root / "ready").is_file():
                    if child.poll() is not None or time.monotonic() >= deadline:
                        raise RuntimeError("Mapped host did not become ready")
                    time.sleep(0.05)
                inside = (root / "ready").read_text()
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
                try:
                    with socket.create_connection(("127.0.0.1", port), timeout=5):
                        raise RuntimeError("Outside client reached a listener")
                except ConnectionRefusedError:
                    pass
                (root / "proceed.tmp").write_text("outside-refused")
                (root / "proceed.tmp").replace(root / "proceed")
                if child.wait(timeout=45) != 0:
                    raise RuntimeError("Mapped host failed its final observation or shutdown")
                if (root / "passed").read_text() != "mapped-host-state-unchanged":
                    raise RuntimeError("No final mapped-host observation")
                print("PASS: distinct namespaces, same-port outside control, outside connection refused,"
                      " mapped HTTP/read/history unchanged and host stopped")
            finally:
                if child.poll() is None:
                    child.kill()
                    child.wait(timeout=10)
                log.seek(0)
                print(log.read(), end="")


if __name__ == "__main__":
    run(sys.argv[1:])
