import csv
from itertools import product
import os
from pathlib import Path
import subprocess
import tempfile
import unittest


BIN = Path(__file__).resolve().parents[1] / "bin"
LOCI = ("control", "threshold", "mono", "poly", "fixed", "out_only",
        "out_match", "mixed", "out_threshold")
SEED_SCRIPT = """import random, runpy, sys
random.seed(23)
sys.argv.pop(0)
runpy.run_path(sys.argv[0], run_name="__main__")
"""


def write_fixture(path, marker):
    with path.open("w") as stream:
        for locus, pop in product(LOCI, ("A", "B", "O")):
            copies = 6 if pop != "O" else (2 if locus == "mixed" else 1)
            for copy in range(copies):
                seq = list("GCT" * 12 + "TAA")
                if pop in ("A", "B") and copy == 0:
                    seq[5] = "C"
                if (locus, pop, copy) == ("threshold", "A", 0) or (locus, pop) == ("out_threshold", "O"):
                    for i in (8, 11, 14, 17, 20):
                        seq[i] = marker
                if (locus, pop, copy) == ("poly", "A", 1):
                    seq[8] = "C"
                if (locus == "fixed"
                    or pop == "A" and copy == 0 and locus in ("mono", "poly", "out_match", "mixed")
                    or pop == "O" and (locus in ("out_only", "out_match") or (locus, copy) == ("mixed", 0))):
                    seq[8] = marker
                stream.write(f">{locus}|{pop}|{copy // 2}|{copy % 2 + 1}\n{''.join(seq)}\n")


def preprocess(work, fasta, populations, region, outgroup):
    script = BIN / ("fasta2ABC_1pop.py" if populations == 1 else "fasta2ABC_2pops.py")
    nref = [] if populations == 1 else ["10000"]
    return subprocess.run(
        ["pypy", "-c", SEED_SCRIPT, str(script), str(fasta), "run", *"AB"[:populations],
         outgroup, region, "6", "0.1", "6", *nref, "2e-8", "0.5", str(BIN)],
        cwd=work, capture_output=True, text=True, timeout=15,
        env={**os.environ, "PYTHONHASHSEED": "0"},
    )


class FastaMissingDataTests(unittest.TestCase):
    def test_gap_and_n_equivalence_in_every_branch(self):
        for populations, region, outgroup in product((1, 2), ("coding", "noncoding"), ("NA", "O")):
            with self.subTest(populations=populations, region=region, outgroup=outgroup), tempfile.TemporaryDirectory() as temp:
                root = Path(temp)
                stem = "A" if populations == 1 else "A_B"
                runs = []
                for directory, marker in (("masked", "N"), ("gapped", "-")):
                    work = root / directory
                    work.mkdir()
                    fasta = work / "fixture.fas"
                    write_fixture(fasta, marker)
                    original = fasta.read_bytes()
                    result = preprocess(work, fasta, populations, region, outgroup)
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertEqual(fasta.read_bytes(), original)
                    runs.append(work / "run")
                masked, gapped = runs
                for filename in ("nLoci.txt", "bpfile", f"{stem}_infos.txt", f"{stem}.ms"):
                    self.assertEqual((masked / filename).read_bytes(), (gapped / filename).read_bytes(), filename)

                with (masked / f"{stem}_infos.txt").open() as stream:
                    included = [row["locusName"] for row in csv.DictReader(stream, delimiter="\t")]
                self.assertEqual(included, [name for name in LOCI if name != "threshold"
                                           and (outgroup == "NA" or name != "out_threshold")])

                for project in runs:
                    result = subprocess.run(
                        ["pypy", str(BIN / f"mscalc_{populations}pop_observedDataset_SFS.py"),
                         project.name, str(int(outgroup != "NA"))],
                        cwd=project.parent, input=(project / f"{stem}.ms").read_text(),
                        capture_output=True, text=True, timeout=5,
                    )
                    self.assertEqual(result.returncode, 0, result.stderr)
                for filename in ("ABCstat_loci.txt", "ABCstat_global.txt", "ABCjsfs.txt"):
                    self.assertEqual((masked / filename).read_bytes(), (gapped / filename).read_bytes(), filename)
                with (masked / "ABCstat_loci.txt").open() as stream:
                    self.assertEqual([row["dataset"] for row in csv.DictReader(stream, delimiter="\t")], included)
