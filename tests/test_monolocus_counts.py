from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


BIN = Path(__file__).resolve().parents[1] / "bin"


def write_fixture(work, loci):
    project = work / "run"
    for category in ("migration", "isolation"):
        (project / "locus_modelComp" / category).mkdir(parents=True)
    lengths = [120] if loci == 1 else [90, 120, 180]
    bpfile = "# validation\n" + "\n".join(
        "\t".join(map(str, column))
        for column in (lengths, [6] * loci, [6] * loci, [5] * loci, [1] * loci)
    ) + "\n"
    (project / "bpfile").write_text(bpfile)
    posterior = work / "posterior.txt"
    posterior.write_text(
        "N1\tN2\tNa\tTsplit\tTsc\tM12\tM21\tnBarriersM12\tnBarriersM21"
        "\tfounders1\tfounders2\tTdem1\tTdem2\n"
        "1\t1.2\t1\t1.4\t0.4\t0.8\t1.1\t1\t1\t0.8\t0.9\t0.2\t0.3\n"
    )
    return project, posterior, bpfile


def launch(work, model, growth, nmultilocus, posterior):
    return subprocess.run(
        [sys.executable, str(BIN / "submit_simulations_2pop_test_monolocus.py"),
         "0", str(nmultilocus), "1", model, "A", "B", "locus_modelComp",
         str(posterior), "run", "bimodal", str(BIN), growth],
        cwd=work, capture_output=True, text=True, timeout=30,
    )


class MonolocusCountTests(unittest.TestCase):
    def test_heterogeneous_migration_uses_one_replicate_per_prior_row(self):
        nmultilocus = 8
        for model, growth in (("IM_2M_1N", "constant"), ("SC_2M_1N", "variable")):
            for loci in (1, 3):
                with self.subTest(model=model, growth=growth, loci=loci), tempfile.TemporaryDirectory() as run:
                    work = Path(run)
                    project, posterior, bpfile = write_fixture(work, loci)
                    result = launch(work, model, growth, nmultilocus, posterior)
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertEqual((project / "bpfile").read_text(), bpfile)
                    for category in ("migration", "isolation"):
                        with self.subTest(category=category):
                            batch = project / "locus_modelComp" / category
                            self.assertEqual((batch / "bpfile").read_text().splitlines()[1], "120.0")
                            ms = (batch / "tmp.ms").read_text().splitlines()
                            records = [line.split()[1:] for line in ms if line.startswith("//")]
                            self.assertEqual(len(records), nmultilocus)
                            self.assertEqual(sum(line.startswith("segsites:") for line in ms), nmultilocus)
                            for filename, columns in (("ABCstat.txt", 48), ("ABCjsfs.txt", 49),
                                                      ("priorfile.txt", None)):
                                rows = (batch / filename).read_text().splitlines()
                                self.assertEqual(len(rows) - 1, nmultilocus, filename)
                                if columns is not None:
                                    self.assertTrue(all(len(row.split("\t")) == columns for row in rows), filename)
                            priors = (batch / "priorfile.txt").read_text().splitlines()
                            m12 = priors[0].split().index("M12")
                            values = [float(row.split()[m12]) for row in priors[1:]]
                            self.assertEqual(values, [0.8 if category == "migration" else 0] * nmultilocus)
                            self.assertEqual(int(ms[0].split()[2]), nmultilocus)

    def test_isolation_model_does_not_request_locus_training_simulations(self):
        for loci in (1, 3):
            with self.subTest(loci=loci), tempfile.TemporaryDirectory() as run:
                work = Path(run)
                project, posterior, _ = write_fixture(work, loci)
                result = launch(work, "SI_1N", "constant", 8, posterior)
                self.assertEqual(result.returncode, 0, result.stderr)
                for category in ("migration", "isolation"):
                    batch = project / "locus_modelComp" / category
                    self.assertEqual((batch / "ABCstat.txt").read_text(), "")
                    self.assertFalse((batch / "tmp.ms").exists())
