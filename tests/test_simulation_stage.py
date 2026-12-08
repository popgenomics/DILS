import csv
import math
from pathlib import Path
import subprocess
import tempfile
import unittest

import yaml


BIN = Path(__file__).resolve().parents[1] / "bin"


def read_table(path):
    with path.open() as handle:
        reader = csv.reader(handle, delimiter="\t")
        return next(reader), list(reader)


class SimulationStageTests(unittest.TestCase):
    def test_batch_rows_and_spectrum_totals(self):
        for populations, model in ((1, "Constant_1N"), (2, "SI_1N")):
            with self.subTest(populations=populations), tempfile.TemporaryDirectory() as run:
                work = Path(run)
                project = work / "run"
                project.mkdir()
                rates = "2.763e-8\t2.763e-8\n1.3815e-8\t1.3815e-8\n"
                samples_b = ""
                if populations == 2:
                    samples_b = "8\t6\n"
                    rates = "3.3156\t4.9734\n1.6578\t2.4867\n"
                bpfile = "# validation\n120\t180\n6\t8\n" + samples_b + rates
                (project / "bpfile").write_text(bpfile)
                (project / "nLoci.txt").write_text("2\n")

                config = yaml.safe_load(
                    (BIN / f"example_config_{populations}pop.yaml").read_text()
                )
                config_path = work / "run.yaml"
                config.update(config_yaml=str(config_path), timeStamp="run", lightMode=True)
                config_path.write_text(yaml.safe_dump(config))
                batch = project / "modelComp" / f"{model}_0"
                result = subprocess.run(
                    [
                        "snakemake", str(batch.relative_to(work) / "ABCstat.txt"),
                        "--snakefile", str(BIN / f"Snakefile_{populations}pop"),
                        "--configfile", str(config_path), "--cores", "2",
                        "--allowed-rules", "simulationsModelComp",
                        "--shared-fs-usage", "none",
                    ],
                    cwd=work, capture_output=True, text=True, timeout=60,
                )
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual((batch / "bpfile").read_text(), bpfile)
                stats_header, stats = read_table(batch / "ABCstat.txt")
                sfs_header, spectra = read_table(batch / "ABCjsfs.txt")
                prior_header, priors = read_table(batch / "priorfile.txt")
                self.assertEqual((len(stats), len(spectra), len(priors)), (1000, 1000, 1000))
                self.assertEqual(len(stats_header), 9 if populations == 1 else 48)
                self.assertEqual(len(sfs_header), 8 if populations == 1 else 81)
                self.assertEqual(prior_header, ["N"] if populations == 1 else ["N1", "N2", "Na", "Tsplit"])
                segsites = stats_header.index("bialsites_avg")
                for replicate, (stat, spectrum, prior) in enumerate(zip(stats, spectra, priors)):
                    self.assertEqual(len(stat), len(stats_header))
                    self.assertEqual(len(spectrum), len(sfs_header))
                    self.assertEqual(len(prior), len(prior_header))
                    self.assertTrue(all(math.isfinite(float(value)) for value in stat + spectrum + prior))
                    self.assertEqual(int(stat[0]), replicate)
                    self.assertEqual(sum(map(float, spectrum)), 2 * float(stat[segsites]))

    def test_same_ms_input_gives_same_observed_and_simulated_predictors(self):
        examples = (
            (1, ["11", "10", "10", "00", "00", "00"], 2),
            (2, ["011", "010", "010", "000", "000", "000",
                 "110", "110", "110", "100", "100", "100"], 3),
        )
        for populations, haplotypes, sites in examples:
            with self.subTest(populations=populations), tempfile.TemporaryDirectory() as run:
                work = Path(run)
                observed = work / "observed"
                observed.mkdir()
                bpfile = "# validation\n120\n" + "6\n" * populations + "1e-8\n1e-8\n"
                (work / "bpfile").write_text(bpfile)
                (observed / "bpfile").write_text(bpfile)
                positions = " ".join(str(pos / 10) for pos in range(1, sites + 1))
                ms_data = (
                    f"//known\nsegsites: {sites}\npositions: {positions}\n"
                    + "\n".join(haplotypes) + "\n\n"
                )
                stem = f"mscalc_{populations}pop"
                for script, args in (
                    (f"{stem}_observedDataset_SFS.py", ["observed", "0"]),
                    (f"{stem}_SFS.py", ["0"]),
                ):
                    subprocess.run(
                        ["pypy", str(BIN / script), *args], input=ms_data,
                        cwd=work, text=True, capture_output=True, check=True, timeout=15,
                    )
                sim_header, [sim_stat] = read_table(work / "ABCstat.txt")
                obs_header, [obs_stat] = read_table(observed / "ABCstat_global.txt")
                self.assertEqual(sim_header, obs_header)
                self.assertEqual(sim_stat[1:], obs_stat[1:])
                self.assertEqual(float(sim_stat[sim_header.index("bialsites_avg")]), sites)
                self.assertEqual(
                    read_table(work / "ABCjsfs.txt"),
                    read_table(observed / "ABCjsfs.txt"),
                )
