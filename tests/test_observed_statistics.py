import csv
import json
from pathlib import Path
import subprocess
import tempfile
import unittest


REPO = Path(__file__).resolve().parents[1]


class ObservedStatisticsTests(unittest.TestCase):
    def test_synthetic_alignment_through_both_workflows(self):
        for populations in (1, 2):
            with self.subTest(populations=populations), tempfile.TemporaryDirectory() as run:
                work = Path(run)
                fasta = work / "input.fas"
                with fasta.open("w") as handle:
                    for population in "AB"[:populations]:
                        for sample in range(6):
                            fixed = "A" if population == "A" else "C"
                            shared = "C" if sample < 3 else "A"
                            private = "T" if population == "A" and sample == 0 else "A"
                            handle.write(f">locus|{population}|{sample // 2}|{sample % 2 + 1}\n")
                            handle.write(fixed + shared + private + "A" * 120 + "\n")
                config_path = work / "run.yaml"
                config = {
                    "mail_address": "user@example.org", "infile": str(fasta),
                    "region": "noncoding", "nspecies": populations, "nameA": "A",
                    "nameOutgroup": "NA", "lightMode": True, "config_yaml": str(config_path),
                    "timeStamp": "run", "max_N_tolerated": 0.2, "Lmin": 100,
                    "nMin": 6, "mu": 2.763e-8, "rho_over_theta": 0.5,
                }
                if populations == 2:
                    config.update(nameB="B", useSFS=1, population_growth="constant",
                                  modeBarrier="bimodal", N_max=500000)
                config_path.write_text(json.dumps(config))
                targets = ["run/ABCstat_loci.txt"]
                rules = ["fasta2ABC_1pop"]
                if populations == 2:
                    targets.append("run/results_recombination.txt")
                    rules = ["fasta2ABC_2pops", "RNAseqFGT"]
                result = subprocess.run(
                    [
                        "snakemake", *targets,
                        "--snakefile", str(REPO / "bin" / f"Snakefile_{populations}pop"),
                        "--configfile", str(config_path), "--cores", "2",
                        "--allowed-rules", *rules,
                        "--shared-fs-usage", "none",
                    ],
                    cwd=work, capture_output=True, text=True, timeout=90,
                )
                self.assertEqual(result.returncode, 0, result.stderr)

                project = work / "run"
                self.assertEqual((project / "nLoci.txt").read_text().strip(), "1")
                bpfile = (project / "bpfile").read_text().splitlines()
                self.assertEqual(float(bpfile[1]), 123)
                self.assertEqual(list(map(int, bpfile[2:2 + populations])), [6] * populations)
                if populations == 1:
                    header, row = (project / "ABCstat_loci.txt").read_text().splitlines()
                    self.assertEqual(header.split("\t"),
                                     ["dataset", "bialsites_avg", "piA_avg", "thetaA_avg", "DtajA_avg"])
                    self.assertEqual(len(row.split("\t")), 5)
                else:
                    self.assertIn("locus", (project / "results_recombination.txt").read_text())
                for filename in ("ABCstat_loci.txt", "ABCstat_global.txt"):
                    with (project / filename).open() as handle:
                        row, = csv.DictReader(handle, delimiter="\t")
                    self.assertEqual(float(row["bialsites_avg"]), 1 + populations)
                    # The 3:3 split gives 9 unlike pairs; the singleton gives 5.
                    self.assertAlmostEqual(float(row["piA_avg"]), 14 / (15 * 123), delta=5e-6)
                    if populations == 2:
                        self.assertAlmostEqual(float(row["piB_avg"]), 9 / (15 * 123), delta=5e-6)
                        # 36 fixed, 18 shared-site and 6 private-site unlike pairs.
                        self.assertAlmostEqual(float(row["divAB_avg"]), 60 / (36 * 123), delta=5e-6)
                with (project / "ABCjsfs.txt").open() as handle:
                    spectrum, = csv.DictReader(handle, delimiter="\t")
                self.assertEqual(len(spectrum), 6 if populations == 1 else 49)
                nonzero = {key: float(value) for key, value in spectrum.items() if float(value)}
                if populations == 1:
                    self.assertEqual(nonzero, {"fA1": 1, "fA3": 1})
                else:
                    self.assertEqual(nonzero, {"fA0_fB6": 0.5, "fA6_fB0": 0.5,
                                              "fA1_fB0": 1, "fA3_fB3": 1})
