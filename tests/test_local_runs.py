from dataclasses import replace
import io
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import unittest
from unittest.mock import patch

import yaml
from streamlit.testing.v1 import AppTest

REPO = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO / "streamlit"))
import run_manager
import settings


class LocalRunTests(unittest.TestCase):
    def setUp(self):
        self.home = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.runs_root = self.home / "runs"
        self.lock = self.home / "account.lock"
        self.enterContext(patch.object(run_manager, "_LOCAL_ACCOUNT_LOCK", self.lock))
        self.enterContext(patch.object(settings, "SETTINGS_PATH", self.home / "settings.yaml"))
        self.enterContext(patch.dict(os.environ, {"DILS_RUNS_ROOT": str(self.runs_root)}))
        self.executable = self.home / "snakemake"
        self.executable.write_text(
            f"#!{sys.executable}\n"
            "from pathlib import Path\n"
            "import os, sys, time, yaml\n"
            "config = yaml.safe_load(Path(sys.argv[sys.argv.index('--configfile') + 1]).read_text())\n"
            "Path('cpus').write_text(str(len(os.sched_getaffinity(0))))\n"
            "Path('started').touch()\n"
            "if config['gate']:\n"
            "    until = time.monotonic() + 10\n"
            "    while not Path('continue').exists() and time.monotonic() < until:\n"
            "        time.sleep(0.02)\n"
            "    if not Path('continue').exists():\n"
            "        sys.exit(99)\n"
            "if config['archive']:\n"
            "    Path(config['timeStamp'] + '.tar.gz').write_bytes(b'results fixture')\n"
            "sys.exit(config['exit'])\n"
        )
        self.executable.chmod(0o755)
        self.settings = replace(settings.load_settings(), snakemake_executable=str(self.executable))

    def prepare(self, name, *, gate=False, archive=True, exit_code=0):
        paths = run_manager.plan_run_paths(self.settings, run_id=name)
        created = run_manager.create_run_files(
            paths, io.BytesIO(b">fixture\nACGT\n"),
            yaml.safe_dump(dict(timeStamp=name, gate=gate, archive=archive, exit=exit_code)),
            {"nspecies": 1, "execution_mode": "local"},
        )
        return paths, created.metadata_path

    def wait_for(self, condition):
        until = time.monotonic() + 8
        while not condition():
            if time.monotonic() >= until:
                self.fail("Timed out waiting for the local worker.")
            time.sleep(0.02)

    def test_worker_survives_submitter_and_prevents_concurrent_runs(self):
        paths, metadata_path = self.prepare("first", gate=True)
        _, second = self.prepare("second")
        self.addCleanup((paths.work_dir / "continue").touch, exist_ok=True)
        # Exit the process that launched the analysis before allowing it to finish.
        subprocess.run(
            [sys.executable, "-c",
             "from dataclasses import replace\n"
             "from pathlib import Path\n"
             "import sys\n"
             "import run_manager, settings\n"
             "run_manager._LOCAL_ACCOUNT_LOCK = Path(sys.argv[1])\n"
             "settings.SETTINGS_PATH = Path(sys.argv[2])\n"
             "cfg = replace(settings.load_settings(), snakemake_executable=sys.argv[3])\n"
             "run_manager.launch_local_run(cfg, Path(sys.argv[4]))\n",
             str(self.lock), str(settings.SETTINGS_PATH), str(self.executable), str(metadata_path)],
            cwd=REPO / "streamlit", timeout=5, check=True,
        )
        self.wait_for(lambda: (paths.work_dir / "started").is_file())
        self.assertEqual(run_manager.refresh_local_status(self.settings, metadata_path)["status"], "running")
        with self.assertRaises(run_manager.LocalRunBusy):
            run_manager.launch_local_run(self.settings, second)
        self.assertEqual(run_manager.load_run_metadata(second)["status"], "created")

        (paths.work_dir / "continue").touch()
        self.wait_for(lambda: run_manager.load_run_metadata(metadata_path)["status"] == "completed")
        completed = run_manager.refresh_local_status(self.settings, metadata_path)
        self.assertEqual(completed["local_exit_code"], 0)
        self.assertEqual(completed["final_archive_path"], str(paths.expected_archive_path))
        self.assertEqual(int((paths.work_dir / "cpus").read_text()), run_manager.local_cpus(self.settings))
        self.assertEqual(
            {run.run_id: run.status for run in run_manager.list_existing_runs(self.settings)},
            {"first": "completed", "second": "created"},
        )

    def test_existing_runs_refreshes_status_and_offers_download(self):
        settings.SETTINGS_PATH.write_text("execution_mode: local\nlocal_dev_mode: false\n")
        paths, metadata_path = self.prepare("view", gate=True)
        self.addCleanup((paths.work_dir / "continue").touch, exist_ok=True)
        run_manager.launch_local_run(self.settings, metadata_path)

        app = AppTest.from_file(str(REPO / "streamlit" / "app.py")).run()
        app.sidebar.radio[0].set_value("Existing runs").run()
        self.assertFalse(app.exception)
        self.assertIn("**Current status:** `running`", [item.value for item in app.markdown])

        (paths.work_dir / "continue").touch()
        self.wait_for(lambda: run_manager.load_run_metadata(metadata_path)["status"] == "completed")
        app.run()
        self.assertFalse(app.exception)
        self.assertIn("**Current status:** `completed`", [item.value for item in app.markdown])
        self.assertEqual(len(app.get("download_button")), 1)

    def test_failed_or_missing_archive_status_is_recorded(self):
        for exit_code, archive, status in (
            (7, True, "failed"),
            (0, False, "completed_missing_archive"),
        ):
            with self.subTest(status=status):
                self.lock = self.home / f"{status}.lock"
                with patch.object(run_manager, "_LOCAL_ACCOUNT_LOCK", self.lock):
                    _, path = self.prepare(status, archive=archive, exit_code=exit_code)
                    run_manager.launch_local_run(self.settings, path)
                    self.wait_for(lambda: run_manager.load_run_metadata(path)["status"] == status)
                result = run_manager.refresh_local_status(self.settings, path)
                self.assertEqual(result["local_exit_code"], exit_code)
                self.assertEqual(result["final_archive_exists"], archive)

    def test_missing_worker_does_not_count_as_success(self):
        paths, metadata_path = self.prepare("interrupted")
        run_manager.update_run_metadata(metadata_path, {"status": "running"})
        paths.expected_archive_path.touch()
        result = run_manager.refresh_local_status(self.settings, metadata_path)
        self.assertEqual(result["status"], "unknown")
        self.assertTrue(result["final_archive_exists"])
        self.assertNotIn("local_exit_code", result)

    def test_slurm_requires_explicit_selection(self):
        self.assertEqual((self.settings.execution_mode, self.settings.default_cpus), ("local", 2))
        for legacy_config in ("local_dev_mode: false\n", "default_memory_gb: 10\n", "sbatch_executable: sbatch\n"):
            settings.SETTINGS_PATH.write_text(legacy_config)
            with self.assertRaisesRegex(ValueError, "execution_mode: slurm"):
                settings.load_settings()
        settings.SETTINGS_PATH.write_text("execution_mode: slurm\n")
        configured = settings.load_settings()
        self.assertEqual((configured.execution_mode, configured.default_cpus), ("slurm", 10))
