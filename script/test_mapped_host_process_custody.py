"""Focused subprocess tests for the selected outside TCP observation."""
import socket
import subprocess
import sys
import unittest

from check_mapped_host_process_custody import TCP_PROBE


class OutsideTCPProbeTest(unittest.TestCase):
    def probe(self, port):
        return subprocess.run(
            [sys.executable, "-I", "-S", "-c",
             "import errno, socket, sys\nprovider_port = int(sys.argv[1])\n" + TCP_PROBE,
             str(port)], capture_output=True, text=True, timeout=10)

    def test_closed_provider_port_with_working_tcp(self):
        # Bound but not listening: no competing listener can take this port.
        with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as server:
            server.bind(("127.0.0.1", 0))
            result = self.probe(server.getsockname()[1])
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertIn("DENIED provider TCP port: connection refused", result.stdout)

    def test_reachable_provider_port_is_not_refusal(self):
        with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as server:
            server.bind(("127.0.0.1", 0))
            server.listen(1)
            result = self.probe(server.getsockname()[1])
        self.assertNotEqual(0, result.returncode)
        self.assertIn("Outside observer reached provider TCP port", result.stderr)
        self.assertNotIn("DENIED provider TCP port", result.stdout)


if __name__ == "__main__":
    unittest.main()
