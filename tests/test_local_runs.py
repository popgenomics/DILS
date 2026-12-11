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
from views.new_run_preview import _CREATED_RUN_KEY, _RUN_ID_KEY


BACKGROUND_MESSAGE = (
    "Your analysis continues even if you refresh this page, close your browser or stop the DILS web interface. "
    "Use Existing runs to check its progress later. Keep your computer running."
)


class LocalRunTests(unittest.TestCase):
    def setUp(self):
        self.home = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.runs_root = self.home / "runs"
        self.lock = self.home / "account.lock"
        self.enterContext(patch.object(run_manager, "_LOCAL_ACCOUNT_LOCK", self.lock))
        self.enterContext(patch.object(settings, "SETTINGS_PATH", self.home / "settings.yaml"))
        self.enterContext(patch.dict(os.environ, {"DILS_RUNS_ROOT": str(self.runs_root)}))
        os.environ.pop("DILS_WEB_DEV_MODE", None)
        os.environ.pop("DILS_WEB_CORES", None)
        self.executable = self.home / "snakemake"
        self.executable.write_text(
            f"#!{sys.executable}\n"
            "from pathlib import Path\n"
            "import os, sys, time, yaml\n"
            "config = yaml.safe_load(Path(sys.argv[sys.argv.index('--configfile') + 1]).read_text())\n"
            "Path('cpus').write_text(str(len(os.sched_getaffinity(0))))\n"
            "Path('snakemake-cpus').write_text(sys.argv[sys.argv.index('-j') + 1])\n"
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
        self.assertEqual((paths.work_dir / "cpus").read_text(), "2")
        self.assertEqual((paths.work_dir / "snakemake-cpus").read_text(), "2")
        self.assertEqual(
            {run.run_id: run.status for run in run_manager.list_existing_runs(self.settings)},
            {"first": "completed", "second": "created"},
        )

    def test_existing_runs_refreshes_status_and_offers_download(self):
        settings.SETTINGS_PATH.write_text("execution_mode: local\nlocal_dev_mode: true\n")
        os.environ["DILS_WEB_DEV_MODE"] = "0"
        paths, metadata_path = self.prepare("view", gate=True)
        self.addCleanup((paths.work_dir / "continue").touch, exist_ok=True)
        run_manager.launch_local_run(self.settings, metadata_path)

        app = AppTest.from_file(str(REPO / "streamlit" / "app.py")).run()
        self.assertEqual(app.sidebar.radio[0].options,
                         ["Submit DILS analysis", "Results viewer", "Help", "Existing runs"])
        self.assertIn("Local analyses use up to 2 CPUs. One analysis at a time.",
                      [item.value for item in app.caption])
        app.session_state[_RUN_ID_KEY] = paths.run_id
        app.session_state[_CREATED_RUN_KEY] = {
            "run_id": paths.run_id,
            "metadata_path": str(metadata_path),
        }
        for page in ("Submit DILS analysis", "Existing runs"):
            with self.subTest(page=page):
                app.sidebar.radio[0].set_value(page).run()
                self.assertFalse(app.exception)
                self.assertIn("**Current status:** `running`", [item.value for item in app.markdown])
                self.assertIn(BACKGROUND_MESSAGE, [item.value for item in app.caption])

        (paths.work_dir / "continue").touch()
        self.wait_for(lambda: run_manager.load_run_metadata(metadata_path)["status"] == "completed")
        app.run()
        self.assertFalse(app.exception)
        self.assertIn("**Current status:** `completed`", [item.value for item in app.markdown])
        self.assertNotIn(BACKGROUND_MESSAGE, [item.value for item in app.caption])
        self.assertEqual(len(app.get("download_button")), 1)

    @unittest.skipUnless(len(os.sched_getaffinity(0)) >= 8, "needs at least eight CPUs")
    def test_web_override_reaches_snakemake_worker(self):
        settings.SETTINGS_PATH.write_text("default_cpus: 4\n")
        os.environ["DILS_WEB_CORES"] = "8"
        os.environ["DILS_WEB_DEV_MODE"] = "1"
        app = AppTest.from_file(str(REPO / "streamlit" / "app.py")).run()
        self.assertFalse(app.exception)
        self.assertIn("YAML builder (dev)", app.sidebar.radio[0].options)
        self.assertIn("Local analyses use up to 8 CPUs. One analysis at a time.",
                      [item.value for item in app.caption])

        paths, metadata_path = self.prepare("eight")
        configured = replace(settings.load_settings(), snakemake_executable=str(self.executable))
        run_manager.launch_local_run(configured, metadata_path)
        self.wait_for(lambda: run_manager.load_run_metadata(metadata_path)["status"] == "completed")
        self.assertEqual(run_manager.load_run_metadata(metadata_path)["cpus"], 8)
        self.assertEqual((paths.work_dir / "cpus").read_text(), "8")
        self.assertEqual((paths.work_dir / "snakemake-cpus").read_text(), "8")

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

        app = AppTest.from_file(str(REPO / "streamlit" / "app.py")).run()
        app.sidebar.radio[0].set_value("Existing runs").run()
        app.selectbox[0].set_value("failed").run()
        self.assertFalse(app.exception)
        self.assertIn("**Current status:** `failed`", [item.value for item in app.markdown])
        self.assertNotIn(BACKGROUND_MESSAGE, [item.value for item in app.caption])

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
