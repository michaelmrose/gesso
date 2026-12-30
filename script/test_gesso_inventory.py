"""Check one-to-one file coverage, topic resolution and changed working sources."""
from pathlib import Path
import subprocess
import tempfile
import unittest

import gesso_inventory as guide


class Inventory(unittest.TestCase):
    def test_all_paths_and_topic_references(self):
        root = guide.ROOT
        tracked = set(subprocess.check_output(
            ["git", "ls-files", "-z"], cwd=root).decode().split("\0")[:-1])
        rows, topics = guide.inventory(root)
        lines = list(guide.render(rows, topics))
        split = lines.index("TOPIC INDEX")
        entries = [line.split(" — ", 1) for line in lines[:split] if " — " in line]
        self.assertEqual(sorted(tracked), [path for path, note in entries])
        self.assertTrue(all(note.strip() for path, note in entries))
        self.assertIn(guide.GUIDE, rows)
        indexed = set()
        for line in lines[split + 1:]:
            label, paths = line.split(": ", 1)
            self.assertRegex(label, r"^\$[a-z0-9-]+$")
            self.assertEqual(paths.split(", "), sorted(set(topics[label[1:]])))
            indexed.update(paths.split(", "))
        self.assertEqual(tracked, indexed)
        owners = topics["database-ownership"]
        self.assertIn("src/gesso/assurance/operational_database_owner.clj", owners)
        self.assertIn("test/gesso/assurance/operational_store_custody_test.clj", owners)
        self.assertFalse(any(path.endswith(".svg") for path in owners))

    def test_current_file_contents_and_missing_purpose(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            subprocess.run(["git", "init", "-q"], cwd=root, check=True)
            file = root / "worker.clj"
            file.write_text('(ns demo.worker "Starts the worker.")')
            (root / "private.txt").write_text("do not include")
            subprocess.run(["git", "add", "worker.clj"], cwd=root, check=True)
            file.write_text('(ns demo.worker "Stops the worker.")\n(defn stop! [] nil)')
            rows, _ = guide.inventory(root)
            self.assertEqual({"worker.clj": "Stops the worker. | stop! | demo.worker"}, rows)
            file.write_text("(ns demo.worker)")
            with self.assertRaisesRegex(ValueError, "worker.clj"):
                guide.inventory(root)


if __name__ == "__main__":
    unittest.main()
