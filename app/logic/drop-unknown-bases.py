"""Forget the genes of a freshly typed strain that contain unknown bases.

    drop-unknown-bases.py <database> <strain>

pyMLST stores a gene holding an N (or any other letter but A, C, G and T) as an
allele of its own. Such an allele equals no other, so the strain would seem to
differ from its closest relatives in every such gene. The gene is unknown, not
different: it is left out, like a gene that was not found.

Run by loop-pymlst.sh after `wgMLST add`, before it reports the strain as saved.
Every copy of the gene goes, as the one left would pass for the only one.
"""

import pathlib
import sqlite3
import sys

GENES = (
    "SELECT gene FROM mlst JOIN sequences ON sequences.id = mlst.seqid "
    "WHERE souche = ? AND sequence GLOB '*[^ACGTacgt]*'"
)


def drop(path, strain):
    """Number of genes dropped."""
    # mode=rw: a wrong path is an error, not a new empty database.
    con = sqlite3.connect(pathlib.Path(path).resolve().as_uri() + "?mode=rw", uri=True, timeout=60)
    try:
        with con:
            con.execute("BEGIN IMMEDIATE")
            calls = con.execute(
                f"SELECT gene, seqid FROM mlst WHERE souche = ? AND gene IN ({GENES})", (strain, strain)
            ).fetchall()
            con.executemany("DELETE FROM mlst WHERE souche = ? AND gene = ?", {(strain, gene) for gene, _ in calls})
            # As pyMLST does when it removes a strain.
            con.executemany(
                "DELETE FROM sequences WHERE id = ?1 AND NOT EXISTS (SELECT 1 FROM mlst WHERE seqid = ?1)",
                {(seqid,) for _, seqid in calls},
            )
        return len({gene for gene, _ in calls})
    finally:
        con.close()


if __name__ == "__main__":
    try:
        dropped = drop(*sys.argv[1:])
    except (sqlite3.Error, OSError) as error:
        sys.exit(f"Unknown bases: check failed ({error})")
    if dropped:
        print(f"Unknown bases: ignored {dropped} gene(s)")
