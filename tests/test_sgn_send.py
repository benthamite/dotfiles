"""sgn-send resolves a chat only by its exact name."""

import importlib.machinery
import importlib.util
from pathlib import Path
import sqlite3
import tempfile
import unittest

SOURCE = Path(__file__).resolve().parents[1] / "bin/sgn-send"


class ResolveTests(unittest.TestCase):
    def setUp(self):
        loader = importlib.machinery.SourceFileLoader("sgn_send_test", str(SOURCE))
        spec = importlib.util.spec_from_loader("sgn_send_test", loader)
        self.mod = importlib.util.module_from_spec(spec)
        loader.exec_module(self.mod)
        self.tmp = tempfile.TemporaryDirectory()
        self.mod.DB_PATH = str(Path(self.tmp.name) / "sgn.db")
        conn = sqlite3.connect(self.mod.DB_PATH)
        conn.execute("CREATE TABLE chats (id TEXT PRIMARY KEY, name TEXT)")
        conn.executemany("INSERT INTO chats VALUES (?, ?)",
                         [("a", "Peter Hartree"), ("b", "Peter McIntyre"), ("c", "Ana"), ("d", "Ana"), ("e", None)])
        conn.commit()
        conn.close()

    def tearDown(self):
        self.tmp.cleanup()

    def test_an_exact_name_resolves_whatever_its_case(self):
        self.assertEqual(self.mod.resolve("peter hartree "), "a")

    def test_a_part_of_a_name_is_refused(self):
        with self.assertRaises(SystemExit):
            self.mod.resolve("Peter")

    def test_a_name_two_chats_share_is_refused(self):
        with self.assertRaises(SystemExit):
            self.mod.resolve("Ana")


if __name__ == "__main__":
    unittest.main()
