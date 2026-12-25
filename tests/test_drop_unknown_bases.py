"""Tests of app/logic/drop-unknown-bases.py: python -m unittest tests.test_drop_unknown_bases"""

import sqlite3
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

SCRIPT = Path(__file__).resolve().parent.parent / "app" / "logic" / "drop-unknown-bases.py"


class DropUnknownBases(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.db = Path(folder.name) / "my #1 lab?.db" if sys.platform != "win32" else Path(folder.name) / "my #1 lab.db"
        self.con = sqlite3.connect(self.db)
        self.addCleanup(self.con.close)
        self.con.executescript("""
            CREATE TABLE sequences (id INTEGER PRIMARY KEY, sequence TEXT UNIQUE);
            CREATE TABLE mlst (id INTEGER PRIMARY KEY, souche TEXT, gene TEXT, seqid INTEGER REFERENCES sequences);
            INSERT INTO sequences VALUES (1,'ATGA'),(2,'ATGC'),(3,'ATNA'),(4,'ATNC'),(5,'ATRG'),(6,'ATGG'),(7,'atga');
            INSERT INTO mlst (souche, gene, seqid) VALUES
              ('ref','a',1),('ref','b',2),('ref','c',6),('ref','d',1),
              ('old','a',3),('old','b',2),
              ('new','a',3),('new','b',4),('new','c',5),('new','c',6),('new','d',7);
        """)

    def run_script(self, *args):
        return subprocess.run([sys.executable, "-I", SCRIPT, *args], capture_output=True, text=True)

    def test_only_the_new_strain_loses_its_unknown_genes(self):
        done = self.run_script(self.db, "new")
        self.assertEqual((done.returncode, done.stdout.strip()), (0, "Unknown bases: ignored 3 gene(s)"), done.stderr)
        calls = self.con.execute("SELECT souche, gene, seqid FROM mlst WHERE souche != 'ref' ORDER BY id").fetchall()
        self.assertEqual(calls, [("old", "a", 3), ("old", "b", 2), ("new", "d", 7)], "both copies of c are gone")
        kept = [i for (i,) in self.con.execute("SELECT id FROM sequences ORDER BY id")]
        self.assertEqual(kept, [1, 2, 3, 6, 7], "what other strains use stays")

    def test_a_clean_strain_is_left_alone(self):
        self.con.execute("DELETE FROM mlst WHERE seqid IN (3, 4, 5)")
        self.con.commit()
        before = list(self.con.iterdump())
        self.assertEqual(self.run_script(self.db, "new").stdout, "")
        self.assertEqual(list(self.con.iterdump()), before)

    def test_a_wrong_path_fails_and_creates_nothing(self):
        missing = self.db.with_name("none.db")
        done = self.run_script(missing, "new")
        self.assertNotEqual(done.returncode, 0)
        self.assertIn("check failed", done.stderr)
        self.assertFalse(missing.exists())


if __name__ == "__main__":
    unittest.main()
