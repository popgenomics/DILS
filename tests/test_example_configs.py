from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

import yaml


REPO = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO / "streamlit"))
from config_yaml import fields_for_species, load_canonical_defaults, serialize_yaml


class ExampleConfigTests(unittest.TestCase):
    def test_examples_round_trip_and_build_their_dags(self):
        examples = load_canonical_defaults()
        for populations, config in examples.items():
            with self.subTest(populations=populations), tempfile.TemporaryDirectory() as run:
                work = Path(run)
                self.assertEqual(config["nspecies"], populations)
                self.assertEqual(set(config), set(fields_for_species(populations)))
                if populations == 2:
                    self.assertNotEqual(config["nameA"], config["nameB"])
                    self.assertIn(config["useSFS"], (0, 1))
                config_path = work / "run.yaml"
                config = dict(config, infile=str(REPO / "RNAseqFGT_src" / "test.fas"),
                              config_yaml=str(config_path))
                config_path.write_text(serialize_yaml(config, populations))
                self.assertEqual(yaml.safe_load(config_path.read_text()), config)
                result = subprocess.run(
                    [
                        "snakemake", "--snakefile",
                        str(REPO / "bin" / f"Snakefile_{populations}pop"),
                        "--configfile", str(config_path), "--cores", "2",
                        "--dry-run", "--quiet", "rules", "--shared-fs-usage", "none",
                    ],
                    cwd=work, capture_output=True, text=True, timeout=30,
                )
                self.assertEqual(result.returncode, 0, result.stderr)

    def test_pca_waits_for_first_gof_spectra(self):
        config = load_canonical_defaults()[2]
        with tempfile.TemporaryDirectory() as run:
            work = Path(run)
            config_path = work / "run.yaml"
            config = dict(config, config_yaml=str(config_path), timeStamp="run")
            config_path.write_text(serialize_yaml(config, 2))
            project = work / "run"
            project.mkdir()
            for name in ("ABCstat_global.txt", "ABCjsfs.txt"):
                (project / name).touch()
            for folder, batch in (("best_model", "best_model"), ("gof", "gof"), ("gof_2", "gof")):
                for index in range(10):
                    path = project / folder / f"{batch}_{index}"
                    path.mkdir(parents=True)
                    for name in ("ABCstat.txt", "ABCjsfs.txt"):
                        (path / name).touch()
            missing = project / "gof/gof_0/ABCjsfs.txt"
            missing.unlink()
            command = [
                "snakemake", "run/table_coord_PCA_SS.txt",
                "--snakefile", str(REPO / "bin/Snakefile_2pop"),
                "--configfile", str(config_path), "--cores", "2",
                "--allowed-rules", "gof_2", "PCA_SS",
                "--dry-run", "--shared-fs-usage", "none",
            ]
            result = subprocess.run(command, cwd=work, capture_output=True, text=True, timeout=30)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("run/gof/gof_0/ABCjsfs.txt", result.stdout + result.stderr)
            missing.touch()
            result = subprocess.run(command, cwd=work, capture_output=True, text=True, timeout=30)
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
