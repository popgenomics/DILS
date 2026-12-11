import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

import yaml


REPO = Path(__file__).resolve().parents[1]
PYPY = "pypy3.12-v8.1.1-linux64"


class LauncherTests(unittest.TestCase):
    def setUp(self):
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.checkout = self.root / "DILS"
        self.checkout.mkdir()
        shutil.copy2(REPO / "dils", self.checkout)
        shutil.copy2(REPO / "VERSION", self.checkout)
        shutil.copytree(REPO / "scripts", self.checkout / "scripts")
        shutil.copytree(REPO / "streamlit", self.checkout / "streamlit",
                        ignore=shutil.ignore_patterns("settings.yaml", "__pycache__"))
        (self.checkout / "bin").symlink_to(REPO / "bin")
        self.settings_path = self.checkout / "streamlit" / "settings.yaml"
        self.launcher = self.checkout / "dils"
        self.env = {key: value for key, value in os.environ.items() if not key.startswith("SLURM_")}
        self.runtime = self.checkout / ".dils-runtime"
        self.config = self.root / "my analysis.yaml"
        self.fasta = self.root / "input file.fasta"
        self.fasta.write_text(">fixture\nACGT\n")
        self.record = self.root / "called.json"
        self.env["DILS_TEST_RECORD"] = str(self.record)
        self.env["DILS_TEST_SLURM"] = str(self.root / "scheduler-called")
        self.set_config(1)

    def set_config(self, populations, **changes):
        settings = yaml.safe_load((REPO / "bin" / f"example_config_{populations}pop.yaml").read_text())
        settings.update(infile=str(self.fasta.relative_to(self.root)), lightMode=True, timeStamp="pilot")
        settings.update(changes)
        self.config.write_text(yaml.safe_dump(settings))

    def provide_test_runtime(self):
        prefix = self.runtime / "mamba" / "envs" / "dils" / "bin"
        prefix.mkdir(parents=True)
        for program in ("python", "python3"):
            (prefix / program).symlink_to(sys.executable)
        for program in ("R", "Rscript"):
            (prefix / program).symlink_to("/bin/true")
        (self.runtime / "bin").mkdir()
        pypy = self.runtime / PYPY / "bin" / "pypy3"
        pypy.parent.mkdir(parents=True)
        pypy.symlink_to("/bin/true")
        (self.runtime / "bin" / "pypy").symlink_to(pypy)
        (self.runtime / "environment.ready").touch()

        streamlit = prefix / "streamlit"
        streamlit.write_text(
            "#!/usr/bin/env python3\n"
            "import json, os, sys\n"
            "from pathlib import Path\n"
            "sys.path.insert(0, str(Path(sys.argv[2]).parent))\n"
            "from settings import load_settings\n"
            "cfg = load_settings()\n"
            "record = dict(args=sys.argv[1:], cpus=cfg.default_cpus, dev=cfg.local_dev_mode,\n"
            "              mode=cfg.execution_mode, memory=cfg.default_memory_gb)\n"
            "Path(os.environ['DILS_TEST_RECORD']).write_text(json.dumps(record))\n"
        )
        streamlit.chmod(0o755)

        snakemake = prefix / "snakemake"
        snakemake.write_text(
            "#!/usr/bin/env python3\n"
            "import json, os, shutil, sys, yaml\n"
            "from pathlib import Path\n"
            "cfg = yaml.safe_load(Path(sys.argv[sys.argv.index('--configfile') + 1]).read_text())\n"
            "record = dict(config=cfg, args=sys.argv[1:], cwd=os.getcwd(),\n"
            "              cpus=len(os.sched_getaffinity(0)), fasta=Path(cfg['infile']).read_text(),\n"
            "              paths={name: shutil.which(name) for name in ('python', 'pypy', 'Rscript')},\n"
            "              libraries=os.getenv('R_LIBS_USER'), pythonpath=os.getenv('PYTHONPATH'))\n"
            "Path(os.environ['DILS_TEST_RECORD']).write_text(json.dumps(record))\n"
            "assert '--profile' in sys.argv and '--workflow-profile' in sys.argv\n"
            "if '--dry-run' not in sys.argv:\n"
            "    Path(cfg['timeStamp']).mkdir()\n"
            "    Path(cfg['timeStamp'], 'partial').touch()\n"
            "    if os.environ.get('DILS_TEST_ARCHIVE'):\n"
            "        Path(cfg['timeStamp'] + '.tar.gz').touch()\n"
            "print('workflow output', flush=True)\n"
            "sys.exit(int(os.environ.get('DILS_TEST_EXIT', '0')))\n"
        )
        snakemake.chmod(0o755)
        for tool in ("sbatch", "sacct", "scontrol", "srun"):
            poison = prefix / tool
            poison.write_text('#!/bin/sh\ntouch "$DILS_TEST_SLURM"\nexit 99\n')
            poison.chmod(0o755)
        return prefix

    def launch(self, *args, env=None, cwd=None):
        return subprocess.run(
            [str(self.launcher), *args], env={**self.env, **(env or {})}, cwd=cwd or self.root,
            capture_output=True, text=True, timeout=15,
        )

    def test_help_before_install_and_missing_runtime(self):
        help_text = self.launch("--help")
        self.assertEqual(help_text.returncode, 0)
        self.assertEqual(self.launch().stdout, help_text.stdout)
        self.assertEqual(self.launch("-h").stdout, help_text.stdout)
        for option in ("--dev", "--cores", "--port"):
            self.assertIn(f"./dils web {option}", help_text.stdout)
        missing = self.launch(self.config.name)
        self.assertNotEqual(missing.returncode, 0)
        self.assertIn("bash install.sh", missing.stderr)

    def test_version_without_runtime_or_git_matches_help(self):
        version, date = (self.checkout / "VERSION").read_text().split()
        result = self.launch("--version", env={"TZ": "UTC"})
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertRegex(date, r"^\d{4}-\d{2}-\d{2}$")
        self.assertEqual(result.stdout, f"DILS {version} — {date}\n")
        self.assertIn(f"Version: {version} — {date}\n", self.launch("--help").stdout)

    def test_web_help_and_port(self):
        self.provide_test_runtime()
        help_text = self.launch("web", "--help")
        self.assertEqual(help_text.returncode, 0, help_text.stderr)
        for phrase in ("--dev", "--cores CPUS", "--port PORT", "default: 8501", "user mode", "Slurm"):
            self.assertIn(phrase, help_text.stdout)
        invalid = self.launch("web", "--port", "65536")
        self.assertEqual(invalid.returncode, 2)
        self.assertIn("--port must be between 1 and 65535", invalid.stderr)

    @unittest.skipUnless(len(os.sched_getaffinity(0)) >= 8, "needs at least eight CPUs")
    def test_web_options_and_legacy_settings_precedence(self):
        self.provide_test_runtime()
        for options, dev, cpus, port in (
            ((), False, 2, 8501),
            (("--cores", "8"), False, 8, 8501),
            (("--dev",), True, 2, 8501),
            (("--dev", "--cores", "8"), True, 8, 8501),
            (("--cores", "8", "--port", "8502"), False, 8, 8502),
            (("--dev", "--cores", "8", "--port", "8502"), True, 8, 8502),
        ):
            with self.subTest(options=options):
                result = self.launch("web", *options)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertIn(f"http://127.0.0.1:{port}", result.stdout)
                logged = json.loads(self.record.read_text())
                self.assertEqual((logged["dev"], logged["cpus"]), (dev, cpus))
                self.assertIn(f"--server.port={port}", logged["args"])
                self.assertEqual("--client.toolbarMode=viewer" in logged["args"], not dev)
        self.assertFalse(self.settings_path.exists())

        legacy = b"local_dev_mode: true\ndefault_cpus: 4\n"
        self.settings_path.write_bytes(legacy)
        for options, expected in (
            ((), (False, 4)),
            (("--dev", "--cores", "8"), (True, 8)),
            ((), (False, 4)),
        ):
            with self.subTest(options=options):
                result = self.launch("web", *options, env={"DILS_WEB_DEV_MODE": "1", "DILS_WEB_CORES": "8"})
                self.assertEqual(result.returncode, 0, result.stderr)
                logged = json.loads(self.record.read_text())
                self.assertEqual((logged["dev"], logged["cpus"]), expected)
                self.assertEqual(self.settings_path.read_bytes(), legacy)

    def test_web_rejects_invalid_cpu_requests_without_starting(self):
        self.provide_test_runtime()
        available = len(os.sched_getaffinity(0))
        for count, message in (
            ("0", "at least 1 CPU"),
            ("-2", "at least 1 CPU"),
            ("2.5", "invalid int value"),
            (str(available + 1), f"Only {available} are available"),
        ):
            with self.subTest(count=count):
                result = self.launch("web", "--cores", count)
                self.assertNotEqual(result.returncode, 0)
                self.assertIn(message, result.stderr)
                self.assertFalse(self.record.exists())
        self.settings_path.write_text("default_cpus: 2.5\n")
        self.assertIn("default_cpus", self.launch("web").stderr)
        self.assertFalse(self.record.exists())

    def test_web_preserves_slurm_resources_and_admin_restrictions(self):
        self.provide_test_runtime()
        slurm = b"execution_mode: slurm\ndefault_cpus: 10000\ndefault_memory_gb: 24\nlocal_dev_mode: false\n"
        self.settings_path.write_bytes(slurm)
        result = self.launch("web", "--dev", "--cores", "8")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("administrator", result.stderr)
        self.assertIn("streamlit/settings.yaml", result.stderr)
        self.assertFalse(self.record.exists())
        result = self.launch("web", "--dev")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("enable local_dev_mode", result.stderr)
        self.assertFalse(self.record.exists())
        result = self.launch("web")
        self.assertEqual(result.returncode, 0, result.stderr)
        logged = json.loads(self.record.read_text())
        self.assertEqual((logged["mode"], logged["cpus"], logged["memory"], logged["dev"]),
                         ("slurm", 10000, 24, False))
        self.assertEqual(self.settings_path.read_bytes(), slurm)
        self.assertFalse(Path(self.env["DILS_TEST_SLURM"]).exists())

    def test_invalid_yaml_input_and_cpu_requests(self):
        self.provide_test_runtime()
        for content, message in (
            (None, "YAML file not found"),
            ("[", "DILS:"),
            ("nspecies: 3\n", "Set nspecies to 1 or 2"),
            ("nspecies: 2\n", "Missing YAML settings"),
        ):
            with self.subTest(message=message):
                if content is None:
                    self.config.unlink()
                else:
                    self.config.write_text(content)
                result = self.launch(self.config.name)
                self.assertNotEqual(result.returncode, 0)
                self.assertIn(message, result.stderr)
        self.set_config(1, infile="missing.fasta")
        self.assertIn("FASTA file not found", self.launch(self.config.name).stderr)
        self.set_config(1)
        for count in ("0", "999999"):
            result = self.launch(self.config.name, "--cores", count)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("CPU", result.stderr)
        self.assertFalse(self.record.exists())

    def test_one_cpu_reaches_cli_and_local_web(self):
        self.provide_test_runtime()
        for light_mode in (True, False):
            with self.subTest(light_mode=light_mode):
                self.set_config(1, lightMode=light_mode)
                result = self.launch(self.config.name, "--cores", "1", "--dry-run")
                self.assertEqual(result.returncode, 0, result.stderr)
                record = json.loads(self.record.read_text())
                self.assertEqual(record["cpus"], 1)
                self.assertEqual(record["args"][record["args"].index("--cores") + 1], "1")
        result = self.launch("web", "--cores", "1")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(json.loads(self.record.read_text())["cpus"], 1)

    @unittest.skipUnless(len(os.sched_getaffinity(0)) >= 2, "needs at least two CPUs")
    def test_standard_mode_defaults_to_two_cpus(self):
        self.provide_test_runtime()
        self.set_config(1, lightMode=False)
        result = self.launch(self.config.name, "--dry-run")
        self.assertEqual(result.returncode, 0, result.stderr)
        record = json.loads(self.record.read_text())
        self.assertEqual(record["cpus"], 2)
        self.assertEqual(record["args"][record["args"].index("--cores") + 1], "2")

    @unittest.skipUnless(len(os.sched_getaffinity(0)) >= 2, "needs at least two CPUs")
    def test_selects_workflow_and_resolves_paths_in_fresh_run_directory(self):
        prefix = self.provide_test_runtime()
        for populations in (1, 2):
            with self.subTest(populations=populations):
                if populations == 1:
                    self.set_config(1)
                else:
                    self.set_config(2, infile=str(self.fasta))
                original = self.config.read_bytes()
                result = self.launch(str(self.config), "--dry-run", cwd=self.checkout, env={
                    "PYTHONHOME": "/wrong-python",
                    "PYTHONPATH": "/unrelated-python",
                    "R_LIBS_USER": "/unrelated-r-library",
                    "CONDA_PREFIX": "/unrelated-environment",
                })
                self.assertEqual(result.returncode, 0, result.stderr)
                logged = json.loads(self.record.read_text())
                self.assertIn(f"Snakefile_{populations}pop", logged["args"][1])
                self.assertEqual(logged["cpus"], 2)
                self.assertEqual(logged["fasta"], self.fasta.read_text())
                self.assertEqual(logged["config"]["mu"], 1e-8 if populations == 1 else 2.763e-8)
                self.assertEqual(logged["config"]["config_yaml"], logged["cwd"] + "/run.yaml")
                self.assertEqual(logged["paths"]["python"], str(prefix / "python"))
                self.assertEqual(logged["paths"]["Rscript"], str(prefix / "Rscript"))
                self.assertEqual(logged["paths"]["pypy"], str(self.runtime / "bin" / "pypy"))
                self.assertEqual(logged["libraries"], "NULL")
                self.assertIsNone(logged["pythonpath"])
                self.assertEqual(self.config.read_bytes(), original)
                self.assertFalse(Path(logged["cwd"]).exists())
        self.assertFalse(Path(self.env["DILS_TEST_SLURM"]).exists())

    @unittest.skipUnless(len(os.sched_getaffinity(0)) >= 8, "needs at least eight CPUs")
    def test_explicit_standard_mode_allocation_reaches_snakemake(self):
        self.provide_test_runtime()
        self.set_config(2, lightMode=False)
        result = self.launch(self.config.name, "--cores", "8", "--dry-run")
        self.assertEqual(result.returncode, 0, result.stderr)
        logged = json.loads(self.record.read_text())
        self.assertEqual(logged["cpus"], 8)
        self.assertEqual(logged["args"][logged["args"].index("--cores") + 1], "8")
        self.assertIs(logged["config"]["lightMode"], False)

    @unittest.skipUnless(len(os.sched_getaffinity(0)) >= 2, "needs at least two CPUs")
    def test_slurm_allocation_limits_cpus_without_invoking_scheduler(self):
        self.provide_test_runtime()
        allocation = {"SLURM_JOB_ID": "42", "SLURM_CPUS_PER_TASK": "2"}
        result = self.launch(self.config.name, "--dry-run", "--cores", "2", env=allocation)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(json.loads(self.record.read_text())["cpus"], 2)
        result = self.launch(self.config.name, "--cores", "3", env=allocation)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("Only 2 are available", result.stderr)
        result = self.launch(self.config.name, env={**allocation, "SLURM_NTASKS": "2"})
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("one task", result.stderr)
        self.assertFalse(Path(self.env["DILS_TEST_SLURM"]).exists())

    @unittest.skipUnless(len(os.sched_getaffinity(0)) >= 2, "needs at least two CPUs")
    def test_existing_results_and_failed_intermediates_are_preserved(self):
        self.provide_test_runtime()
        directory, archive = self.root / "pilot", self.root / "pilot.tar.gz"
        directory.mkdir()
        (directory / "previous").touch()
        archive.write_text("previous archive")
        result = self.launch(self.config.name)
        self.assertNotEqual(result.returncode, 0)
        self.assertTrue((directory / "previous").is_file())
        self.assertEqual(archive.read_text(), "previous archive")
        self.assertFalse(self.record.exists())

        self.set_config(1, timeStamp="next")
        incomplete = self.root / "next.dils-run"
        incomplete.symlink_to(self.root / "missing")
        self.assertIn("Output already exists", self.launch(self.config.name).stderr)
        incomplete.unlink()

        result = self.launch(self.config.name, env={"DILS_TEST_EXIT": "7"})
        self.assertEqual(result.returncode, 7, result.stderr)
        self.assertTrue((incomplete / "next" / "partial").is_file())
        self.assertIn("workflow output", (incomplete / "snakemake.log").read_text())
        self.assertIn("--keep-incomplete", json.loads(self.record.read_text())["args"])
        self.assertIn("Output already exists", self.launch(self.config.name).stderr)

    @unittest.skipUnless(len(os.sched_getaffinity(0)) >= 2, "needs at least two CPUs")
    def test_successful_exit_requires_a_results_archive(self):
        self.provide_test_runtime()
        missing = self.launch(self.config.name)
        self.assertEqual(missing.returncode, 1, missing.stderr)
        self.assertIn("did not create", missing.stderr)
        self.assertTrue((self.root / "pilot.dils-run" / "snakemake.log").is_file())

        self.set_config(1, timeStamp="complete")
        complete = self.launch(self.config.name, env={"DILS_TEST_ARCHIVE": "1"})
        self.assertEqual(complete.returncode, 0, complete.stderr)
        self.assertIn("complete.tar.gz", complete.stdout)
