import json
from pathlib import Path
import subprocess
import tempfile
import unittest


REPO = Path(__file__).resolve().parents[1]
FIXTURE = REPO / "RNAseqFGT_src" / "test.fas"


class RecombinationTests(unittest.TestCase):
    def run_rule(self, work, populations, fasta):
        project = work / "run"
        project.mkdir()
        names = ["Emys_orbicularis", "Other"][:populations]
        (project / ("_".join(names) + "_infos.txt")).write_text(
            "locusName\tL_including_N\nContig69\t1320\n"
        )
        (project / "nLoci.txt").write_text("1\n")
        config_path = work / "run.yaml"
        config = {
            "mail_address": "user@example.org", "infile": str(fasta),
            "region": "noncoding", "nspecies": populations, "nameA": names[0],
            "nameOutgroup": "NA", "lightMode": True, "config_yaml": str(config_path),
            "timeStamp": "run", "max_N_tolerated": 0.2, "Lmin": 100,
            "nMin": 6, "mu": 2.763e-8, "rho_over_theta": 0.5,
        }
        if populations == 2:
            config.update(nameB=names[1], useSFS=0, population_growth="constant",
                          modeBarrier="bimodal", N_max=500000)
        config_path.write_text(json.dumps(config))
        return subprocess.run(
            [
                "snakemake", "run/results_recombination.txt",
                "--snakefile", str(REPO / "bin" / f"Snakefile_{populations}pop"),
                "--configfile", str(config_path), "--allowed-rules", "RNAseqFGT",
                "--cores", "2", "--shared-fs-usage", "none",
            ],
            cwd=work, capture_output=True, text=True, timeout=30,
        )

    def test_wrappers_preserve_native_results(self):
        with tempfile.TemporaryDirectory() as directory:
            native = Path(directory) / "native.tsv"
            subprocess.run(
                [REPO / "bin" / "RNAseqFGT", FIXTURE, native],
                capture_output=True, check=True, timeout=10,
            )
            for populations in (1, 2):
                with self.subTest(populations=populations), tempfile.TemporaryDirectory() as run:
                    work = Path(run)
                    result = self.run_rule(work, populations, FIXTURE)
                    self.assertEqual(result.returncode, 0, result.stderr)
                    for output in ("tmp_recombination.txt", "results_recombination.txt"):
                        self.assertEqual((work / "run" / output).read_bytes(), native.read_bytes())

    def test_invalid_fasta_fails_the_rule(self):
        for populations in (1, 2):
            with self.subTest(populations=populations), tempfile.TemporaryDirectory() as run:
                work = Path(run)
                fasta = work / "invalid.fas"
                fasta.write_text(">locus|Population|individual|allele1\nACGT\n")
                result = self.run_rule(work, populations, fasta)
                self.assertNotEqual(result.returncode, 0, result.stderr)
                self.assertIn("does not have 2 alleles", result.stderr)
                self.assertFalse((work / "run" / "results_recombination.txt").exists())

    def test_empty_native_output_fails_the_rule(self):
        with tempfile.TemporaryDirectory() as run:
            work = Path(run)
            fasta = work / "empty.fas"
            fasta.touch()
            result = self.run_rule(work, 1, fasta)
            self.assertNotEqual(result.returncode, 0, result.stderr)
            self.assertIn("RNAseqFGT produced no results", result.stderr)
            self.assertFalse((work / "run" / "results_recombination.txt").exists())
