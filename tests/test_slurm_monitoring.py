from dataclasses import replace
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

from streamlit.testing.v1 import AppTest

REPO = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO / "streamlit"))
import run_manager
import settings
from settings import load_settings
from views.new_run_preview import _render_job_status


class SlurmMonitoringTests(unittest.TestCase):
    def setUp(self):
        temporary = self.enterContext(tempfile.TemporaryDirectory())
        self.enterContext(patch.object(settings, "SETTINGS_PATH", Path(temporary) / "settings.yaml"))
        self.settings = replace(
            load_settings(), runs_root=Path(temporary),
            delete_uploaded_fasta_after_completion=True, notifications_enabled=False,
        )
        self.paths = run_manager.plan_run_paths(self.settings, run_id="dils_test")
        self.paths.metadata_dir.mkdir(parents=True)
        self.paths.work_dir.mkdir()
        self.paths.input_dir.mkdir()
        self.paths.uploaded_fasta_path.write_bytes(b">fixture\nACGT\n")
        self.metadata_path = self.paths.metadata_dir / "metadata.json"
        run_manager.write_run_metadata(self.metadata_path, {
            "run_id": self.paths.run_id, "status": "submitted", "slurm_job_id": "59",
            "uploaded_fasta_saved_path": str(self.paths.uploaded_fasta_path),
        })
        self.disabled = subprocess.CompletedProcess(
            [], 1, "", "Slurm accounting storage is disabled",
        )
        self.expired = subprocess.CompletedProcess([], 1, "", "Invalid job id specified")

    def refresh(self, *responses):
        with patch.object(run_manager.subprocess, "run", side_effect=responses) as run:
            metadata = run_manager.refresh_slurm_status(self.settings, self.metadata_path)
        self.assertEqual(len(responses), run.call_count)
        self.assertEqual(
            run.call_args_list[0].args[0],
            run_manager.build_sacct_command(self.settings, "59"),
        )
        if len(responses) > 1:
            self.assertEqual(
                run.call_args_list[1].args[0], ["scontrol", "--oneliner", "show", "job", "59"],
            )
        return metadata

    def test_sacct_remains_primary_for_pending_and_success(self):
        result = self.refresh(subprocess.CompletedProcess([], 0, "59|PENDING|0:0\n", ""))
        self.assertEqual(result["status"], "pending")
        result = self.refresh(subprocess.CompletedProcess(
            [], 0, "59.batch|FAILED|1:0\n59|COMPLETED|0:0\n", "",
        ))
        self.assertEqual(result["status"], "completed_missing_archive")
        self.assertTrue(self.paths.uploaded_fasta_path.is_file())

    def test_controller_supplies_running_and_terminal_states(self):
        running = subprocess.CompletedProcess([], 0, "JobId=59 JobState=RUNNING ExitCode=0:0", "")
        result = self.refresh(self.disabled, running)
        self.assertEqual(result["status"], "running")
        self.assertTrue(self.paths.uploaded_fasta_path.is_file())

        self.paths.expected_archive_path.touch()
        completed = subprocess.CompletedProcess(
            [], 0, "JobId=59 JobState=COMPLETED ExitCode=0:0", "",
        )
        result = self.refresh(self.disabled, completed)
        self.assertEqual((result["status"], result["slurm_exit_code"]), ("completed", "0:0"))
        self.assertFalse(self.paths.uploaded_fasta_path.exists())

        result = self.refresh(self.disabled, self.expired)
        self.assertEqual((result["status"], result["slurm_exit_code"]), ("completed", "0:0"))
        self.assertIn("last recorded terminal state", result["status_warning"])

    def test_controller_used_when_sacct_has_no_matching_job(self):
        result = self.refresh(
            subprocess.CompletedProcess([], 0, "59.batch|RUNNING|0:0\n", ""),
            subprocess.CompletedProcess([], 0, "JobId=59 JobState=PENDING ExitCode=0:0", ""),
        )
        self.assertEqual(result["status"], "pending")

    def test_existing_slurm_run_refreshes_and_displays_final_results(self):
        config = self.settings.runs_root / "settings.yaml"
        config.write_text("execution_mode: slurm\nlocal_dev_mode: true\n")
        self.paths.expected_archive_path.touch()
        completed = subprocess.CompletedProcess([], 0, "59|COMPLETED|0:0\n", "")
        with (
            patch.object(settings, "SETTINGS_PATH", config),
            patch.dict(os.environ, {"DILS_RUNS_ROOT": str(self.settings.runs_root), "DILS_WEB_DEV_MODE": "0"}),
            patch.object(run_manager.subprocess, "run", return_value=completed) as scheduler,
        ):
            app = AppTest.from_file(str(REPO / "streamlit" / "app.py")).run()
            self.assertFalse(app.exception)
            self.assertEqual(app.sidebar.radio[0].options, ["Submit DILS analysis", "Results viewer", "Help"])
            scheduler.assert_not_called()
            os.environ["DILS_WEB_DEV_MODE"] = "1"
            app.run()
            app.sidebar.radio[0].set_value("Existing runs (dev/admin)").run()
        self.assertFalse(app.exception)
        scheduler.assert_called_once()
        self.assertIn("**Current status:** `completed`", [item.value for item in app.markdown])
        self.assertEqual(len(app.get("download_button")), 1)

    def test_expired_active_record_becomes_unknown_but_archive_is_downloadable(self):
        run_manager.update_run_metadata(self.metadata_path, {
            "status": "running", "slurm_state": "RUNNING", "slurm_exit_code": "0:0",
        })
        self.paths.expected_archive_path.touch()
        result = self.refresh(self.disabled, self.expired)
        self.assertEqual(result["status"], "unknown")
        self.assertIsNone(result["slurm_exit_code"])
        self.assertIn("disabled", result["status_warning"])
        self.assertIn("Invalid job id", result["status_warning"])
        self.assertTrue(result["final_archive_exists"])
        self.assertEqual(result["final_archive_path"], str(self.paths.expected_archive_path))
        self.assertTrue(self.paths.uploaded_fasta_path.is_file())
        with patch("views.new_run_preview.st") as streamlit:
            _render_job_status(result, show_details=False)
        streamlit.info.assert_called_once()
        streamlit.download_button.assert_called_once()
        streamlit.success.assert_not_called()

    def test_commands_unavailable_or_unusable_leave_state_unknown(self):
        result = self.refresh(FileNotFoundError("sacct"), FileNotFoundError("scontrol"))
        self.assertEqual(result["status"], "unknown")
        self.assertFalse(result["final_archive_exists"])
        self.assertIn("Could not query scontrol", result["status_warning"])
        result = self.refresh(
            self.disabled,
            subprocess.CompletedProcess([], 0, "JobId=590 JobState=COMPLETED ExitCode=0:0", ""),
        )
        self.assertEqual(result["status"], "unknown")
        result = self.refresh(
            self.disabled, subprocess.CompletedProcess([], 0, "JobId=59 JobState=COMPLETED", ""),
        )
        self.assertEqual(result["status"], "unknown")

    def test_unsuccessful_job_remains_failed_with_archive(self):
        self.paths.expected_archive_path.touch()
        for state, exit_code in (("TIMEOUT", "0:0"), ("CANCELLED by 1000", "0:15"),
                                 ("FAILED", "1:0"), ("COMPLETED", "1:0")):
            with self.subTest(state=state):
                response = subprocess.CompletedProcess([], 0, f"59|{state}|{exit_code}\n", "")
                result = self.refresh(response)
                self.assertEqual(result["status"], "failed")
                self.assertTrue(result["final_archive_exists"])
                self.assertTrue(self.paths.uploaded_fasta_path.is_file())
                result = self.refresh(self.disabled, self.expired)
                self.assertEqual((result["status"], result["slurm_state"]), ("failed", state))
