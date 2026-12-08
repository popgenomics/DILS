from itertools import product
from pathlib import Path
import subprocess
import tempfile
import unittest

import yaml


BIN = Path(__file__).resolve().parents[1] / "bin"


def write_fixture(path, copies):
    with path.open("w") as stream:
        for population in ("A", "B", "O"):
            for copy in range(1 if population == "O" else copies):
                stream.write(f">locus|{population}|{copy // 2}|{copy % 2 + 1}\n")
                stream.write("GCT" * 12 + "TAA\n")


class ZeroRetainedLociTests(unittest.TestCase):
    def assert_filter_error(self, result):
        self.assertNotEqual(result.returncode, 0)
        for text in ("No loci retained", "max_N_tolerated=0.1", "nMin=6", "nameOutgroup=", "Lmin=100"):
            self.assertIn(text, result.stderr)
        self.assertNotIn("Traceback", result.stderr)

    def test_preprocessing_reports_empty_loci_before_summary_calculation(self):
        for populations, region, outgroup, (copies, lmin) in product(
            (1, 2), ("coding", "noncoding"), ("NA", "O"), ((5, 100), (6, 100), (6, 6))
        ):
            if lmin == 6 and outgroup == "NA":
                continue
            with self.subTest(populations=populations, region=region, outgroup=outgroup, copies=copies, lmin=lmin), tempfile.TemporaryDirectory() as temp:
                work = Path(temp)
                fasta = work / "fixture.fas"
                write_fixture(fasta, copies)
                script = "fasta2ABC_1pop.py" if populations == 1 else "fasta2ABC_2pops.py"
                nref = [] if populations == 1 else ["10000"]
                result = subprocess.run(
                    ["pypy", str(BIN / script), str(fasta), "run", *"AB"[:populations],
                     outgroup, region, str(lmin), "0.1", "6", *nref, "2e-8", "0.5", str(BIN)],
                    cwd=work, capture_output=True, text=True, timeout=15,
                )
                if lmin == 100:
                    self.assert_filter_error(result)
                else:
                    self.assertNotEqual(result.returncode, 0)
                    self.assertIn("mean ingroup–outgroup divergence is zero", result.stderr)
                    self.assertNotIn("Traceback", result.stderr)
                self.assertFalse((work / "run/bpfile").exists())
                self.assertFalse((work / "run/ABCstat_loci.txt").exists())

    def test_observed_targets_stop_at_preprocessing_in_both_snakefiles(self):
        for populations in (1, 2):
            with self.subTest(populations=populations), tempfile.TemporaryDirectory() as temp:
                work = Path(temp)
                fasta = work / "fixture.fas"
                write_fixture(fasta, 6)
                config = yaml.safe_load((BIN / f"example_config_{populations}pop.yaml").read_text())
                config_path = work / "run.yaml"
                config.update(infile=str(fasta), timeStamp="run", config_yaml=str(config_path),
                              nameA="A", nameOutgroup="NA", region="coding", nMin=6,
                              max_N_tolerated=0.1, Lmin=100)
                if populations == 2:
                    config["nameB"] = "B"
                config_path.write_text(yaml.safe_dump(config))
                result = subprocess.run(
                    ["snakemake", "run/ABCstat_loci.txt", "--snakefile",
                     str(BIN / f"Snakefile_{populations}pop"), "--configfile", str(config_path),
                     "--cores", "1", "--shared-fs-usage", "none"],
                    cwd=work, capture_output=True, text=True, timeout=45,
                )
                self.assert_filter_error(result)
                self.assertFalse((work / "run/ABCstat_loci.txt").exists())
                self.assertFalse((work / "run/ABCstat_global.txt").exists())
