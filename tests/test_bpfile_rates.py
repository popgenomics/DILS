import math
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


BIN = Path(__file__).resolve().parents[1] / "bin"
MU = 2.763e-8
POPULATION_SIZE = 10000
NREF = POPULATION_SIZE // 2


class BpfileRateTests(unittest.TestCase):
    def assert_rates(self, actual, expected):
        self.assertEqual(len(actual), len(expected))
        for observed, target in zip(actual, expected):
            self.assertTrue(math.isclose(float(observed), target, rel_tol=1e-12),
                            f"Expected {target:g}, observed {observed}")

    def test_rate_scaling_in_preprocessors_and_prior_generators(self):
        with tempfile.TemporaryDirectory() as run:
            work = Path(run)
            fasta = work / "input.fas"
            with fasta.open("w") as handle:
                for differences in (1, 2):
                    locus = f"locus{differences}"
                    for pop in ("A", "B"):
                        for copy in range(6):
                            variants = differences if copy < 2 else 0
                            sequence = "GCT" + "GCC" * variants + "GCT" * (11 - variants)
                            handle.write(f">{locus}|{pop}|{copy // 2}|{copy % 2 + 1}\n{sequence}TAA\n")
                    handle.write(f">{locus}|outgroup|0|1\n" + "GCT" * 12 + "TAA\n")
            config = work / "prior.yaml"
            config.write_text(
                f"N_min: {POPULATION_SIZE}\nN_max: {POPULATION_SIZE}\n"
                "Tsplit_min: 100\nTsplit_max: 200\n"
            )

            for populations, preprocessor, model, prior_scripts in (
                (1, "fasta2ABC_1pop.py", "Constant_1N", ("priorgen_1pop.py",)),
                (2, "fasta2ABC_2pops.py", "SI_1N", ("priorgen_2pop.py", "priorgen_2pop_popGrowth.py")),
            ):
                population_names = list("AB"[:populations])
                nref_arg = [str(NREF)] if populations == 2 else []
                for region, sites in (("coding", 12), ("noncoding", 39)):
                    for outgroup in ("NA", "outgroup"):
                        # Both ingroups differ from the outgroup twice as often at locus2.
                        scalars = (1, 1) if outgroup == "NA" else (2 / 3, 4 / 3)
                        bpfile_scale = 1 if populations == 1 else 4 * NREF * sites
                        mutation = [MU * scalar * bpfile_scale for scalar in scalars]
                        prior_scale = 4 * POPULATION_SIZE * sites if populations == 1 else 1
                        for ratio in (0, 0.5, 1, 2):
                            with self.subTest(populations=populations, region=region,
                                              outgroup=outgroup, ratio=ratio):
                                result = subprocess.run(
                                    ["pypy", str(BIN / preprocessor), str(fasta), "run",
                                     *population_names, outgroup, region, "6", "0", "6",
                                     *nref_arg, str(MU), str(ratio), str(BIN)],
                                    cwd=work, capture_output=True, text=True, timeout=20,
                                )
                                self.assertEqual(result.returncode, 0, result.stderr)
                                project = work / "run"
                                bpfile = (project / "bpfile").read_text().splitlines()
                                self.assertEqual(list(map(int, bpfile[1].split())), [sites, sites])
                                recombination = [value * ratio for value in mutation]
                                self.assert_rates(bpfile[-2].split(), mutation)
                                self.assert_rates(bpfile[-1].split(), recombination)
                                for script in prior_scripts:
                                    result = subprocess.run(
                                        [sys.executable, str(BIN / script), model, "1", str(config)],
                                        cwd=project, capture_output=True, text=True, timeout=20,
                                    )
                                    self.assertEqual(result.returncode, 0, result.stderr)
                                    rows = [line.split() for line in result.stdout.splitlines()]
                                    self.assert_rates([row[1] for row in rows],
                                                      [value * prior_scale for value in mutation])
                                    self.assert_rates([row[2] for row in rows],
                                                      [value * prior_scale for value in recombination])
