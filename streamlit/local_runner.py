"""Run Snakemake independently of Streamlit and record its result."""

from datetime import datetime, timezone
import os
from pathlib import Path
import subprocess
import sys

from run_manager import (
    _cleanup_uploaded_fasta_after_completion,
    _try_write_lifecycle_notification,
    load_run_metadata,
    reconstruct_run_paths,
    update_run_metadata,
)
from settings import load_settings


def run(metadata_path: Path, command: list[str], locks: tuple[int, int]) -> None:
    metadata = load_run_metadata(metadata_path)
    archive = Path(metadata["expected_archive_path"])
    try:
        settings = load_settings()
    except Exception:
        # A settings error must not prevent the saved command from running.
        settings = None
    if settings is not None:
        _try_write_lifecycle_notification(settings, metadata_path, metadata, "submitted")

    warning = None
    try:
        # Some workflow stages use their own worker count. Limit all descendants.
        cpus = sorted(os.sched_getaffinity(0))[:metadata["cpus"]]
        os.sched_setaffinity(0, cpus)
        code = subprocess.run(command, pass_fds=locks).returncode
    except OSError as exc:
        code = None
        warning = f"Could not start the local workflow: {exc}"

    available = archive.is_file()
    status = "failed"
    if code == 0:
        status = "completed" if available else "completed_missing_archive"
    metadata = update_run_metadata(metadata_path, {
        "status": status,
        "local_exit_code": code,
        "status_checked_at": datetime.now(timezone.utc).isoformat(),
        "status_warning": warning,
        "final_archive_exists": available,
        "final_archive_path": str(archive) if available else None,
    })
    if settings is not None:
        if status == "completed":
            paths = reconstruct_run_paths(settings, metadata=metadata)
            cleanup = _cleanup_uploaded_fasta_after_completion(settings, metadata, paths)
            if cleanup:
                metadata = update_run_metadata(metadata_path, cleanup)
        event = "completed" if status == "completed" else "failed"
        _try_write_lifecycle_notification(settings, metadata_path, metadata, event)


if __name__ == "__main__":
    run(Path(sys.argv[1]), sys.argv[4:], (int(sys.argv[2]), int(sys.argv[3])))
