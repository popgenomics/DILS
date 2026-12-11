"""Validate launch options and run the existing DILS workflows."""
from __future__ import annotations

import argparse
import math
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile

import yaml


ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "streamlit"))
from config_yaml import fields_for_species
from settings import load_settings, local_cpus

SAFE_PATH = re.compile(r"/[A-Za-z0-9_./-]+")
SAFE_NAME = re.compile(r"[A-Za-z0-9_][A-Za-z0-9_.-]*")
SAFE_TIMESTAMP = re.compile(r"[A-Za-z0-9_][A-Za-z0-9_-]*")


def available_cpus() -> list[int]:
    cpus = sorted(os.sched_getaffinity(0))
    if os.environ.get("SLURM_JOB_ID") or os.environ.get("SLURM_CPUS_PER_TASK"):
        for key in ("SLURM_NTASKS", "SLURM_JOB_NUM_NODES", "SLURM_NNODES"):
            if key in os.environ and os.environ[key] != "1":
                raise ValueError("Request one Slurm node and one task. Set CPUs with --cpus-per-task.")
        count = os.environ.get("SLURM_CPUS_PER_TASK", "1")
        if not count.isdecimal() or int(count) < 1:
            raise ValueError("SLURM_CPUS_PER_TASK must be a positive integer.")
        cpus = cpus[:int(count)]
    return cpus


def choose_cpus(light_mode: bool, requested: int | None, available: int) -> int:
    minimum = 2 if light_mode else 8
    mode = "Light mode" if light_mode else "Standard mode"
    if available < minimum:
        raise ValueError(f"{mode} needs {minimum} CPUs for the R steps. Only {available} are available.")
    cores = minimum if requested is None else requested
    if cores < minimum:
        raise ValueError(f"{mode} needs at least {minimum} CPUs for the R steps. You requested {cores}.")
    if cores > available:
        raise ValueError(f"You requested {cores} CPUs. Only {available} are available.")
    return cores


def load_config(path: Path) -> tuple[dict, Path]:
    if not path.is_file():
        raise ValueError(f"YAML file not found: {path}")
    values = yaml.safe_load(path.read_text(encoding="utf-8"))
    if not isinstance(values, dict):
        raise ValueError("The YAML file must contain DILS settings as key-value pairs.")
    populations = values.get("nspecies")
    if type(populations) is not int or populations not in (1, 2):
        raise ValueError("Set nspecies to 1 or 2 in the YAML file.")
    fields = fields_for_species(populations)
    missing = [key for key in fields if key != "config_yaml" and key not in values]
    if missing:
        raise ValueError(f"Missing YAML settings: {', '.join(missing)}.")
    if type(values["lightMode"]) is not bool:
        raise ValueError("Set lightMode to true or false.")
    timestamp = values["timeStamp"]
    if not isinstance(timestamp, str) or not SAFE_TIMESTAMP.fullmatch(timestamp):
        raise ValueError("Use letters, numbers, underscores or hyphens for timeStamp.")
    populations_keys = ("nameA", "nameB", "nameOutgroup") if populations == 2 else ("nameA", "nameOutgroup")
    for key in populations_keys:
        if not isinstance(values[key], str) or not SAFE_NAME.fullmatch(values[key]):
            raise ValueError(f"Set {key} to a FASTA population name without spaces or special characters.")
    if values["region"] not in ("coding", "noncoding"):
        raise ValueError("Set region to coding or noncoding.")
    if populations == 2:
        if values["nameA"] == values["nameB"]:
            raise ValueError("Use different FASTA population names for nameA and nameB.")
        if values["modeBarrier"] not in ("beta", "bimodal"):
            raise ValueError("Set modeBarrier to beta or bimodal.")
        if values["population_growth"] not in ("constant", "variable"):
            raise ValueError("Set population_growth to constant or variable.")
        if type(values["useSFS"]) not in (int, bool) or values["useSFS"] not in (0, 1):
            raise ValueError("Set useSFS to 0 or 1.")
        values["useSFS"] = int(values["useSFS"])
    if not isinstance(values["mail_address"], str) or not re.fullmatch(r"[A-Za-z0-9_.+@%-]*", values["mail_address"]):
        raise ValueError("Set mail_address to an email address without spaces or quotes, or to an empty string.")
    numeric_keys = [key for key in fields if key.endswith(("_min", "_max"))]
    numeric_keys += ["mu", "rho_over_theta", "max_N_tolerated", "Lmin", "nMin"]
    for key in numeric_keys:
        value = values[key]
        if key in ("Lmin", "nMin"):
            if type(value) is not int:
                raise ValueError(f"Set {key} to an integer.")
            continue
        # PyYAML reads scientific notation such as 1e-08 as a string.
        try:
            if isinstance(value, str):
                value = float(value)
            valid = type(value) in (int, float) and math.isfinite(value)
        except (ValueError, OverflowError):
            valid = False
        if not valid:
            raise ValueError(f"Set {key} to a finite number.")
        values[key] = value
    if not isinstance(values["infile"], str) or not values["infile"]:
        raise ValueError("Set infile to the path of your aligned FASTA file.")
    fasta = (path.parent / Path(values["infile"]).expanduser()).resolve()
    if not fasta.is_file():
        raise ValueError(f"FASTA file not found: {fasta}")
    with fasta.open("rb") as handle:
        first_line = next((line for line in handle if line.strip()), b"")
    if not first_line.startswith(b">"):
        raise ValueError(f"The input must be a FASTA file beginning with a > header: {fasta}")
    return values, fasta


def run_snakemake(values: dict, fasta: Path, work: Path, cores: int, dry_run: bool) -> int:
    config = work / "run.yaml"
    input_fasta = work / "input.fasta"
    input_fasta.symlink_to(fasta)
    settings = {**values, "config_yaml": str(config), "infile": str(input_fasta)}
    config.write_text(yaml.safe_dump(settings, sort_keys=False), encoding="utf-8")
    snakefile = ROOT / "bin" / f"Snakefile_{values['nspecies']}pop"
    command = [
        "snakemake", "--snakefile", str(snakefile), "--cores", str(cores),
        "--profile", "none", "--workflow-profile", "none", "--printshellcmds", "--keep-incomplete",
        "--configfile", str(config),
    ]
    if dry_run:
        return subprocess.run([*command, "--dry-run"], cwd=work).returncode

    archive = work / f"{values['timeStamp']}.tar.gz"
    print(f"Running with {cores} CPUs in {work}", flush=True)
    with (work / "snakemake.log").open("xb") as log, subprocess.Popen(
        command, cwd=work, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
    ) as process:
        for chunk in iter(lambda: process.stdout.read1(65536), b""):
            log.write(chunk)
            log.flush()
            sys.stdout.buffer.write(chunk)
            sys.stdout.buffer.flush()
        code = process.wait()
    if code == 0:
        if not archive.is_file():
            print(f"DILS: Snakemake finished but did not create {archive}. Check {work / 'snakemake.log'}.",
                  file=sys.stderr)
            return 1
        print(f"Results: {archive}")
    else:
        print(f"DILS: Analysis failed. The log and remaining files are in {work}.", file=sys.stderr)
    return code


def run_analysis(args: argparse.Namespace) -> int:
    config = args.yaml.expanduser().absolute()
    values, fasta = load_config(config)
    cpus = available_cpus()
    cores = choose_cpus(values["lightMode"], args.cores, len(cpus))
    parent = config.parent.resolve()
    if not SAFE_PATH.fullmatch(str(parent)):
        raise ValueError("Move the YAML to a directory whose path contains no spaces or special characters.")
    os.sched_setaffinity(0, cpus[:cores])
    timestamp = values["timeStamp"]
    work = parent / f"{timestamp}.dils-run"
    for path in (work, parent / timestamp, parent / f"{timestamp}.tar.gz"):
        if path.exists() or path.is_symlink():
            raise ValueError(f"Output already exists: {path}. Choose a new timeStamp in the YAML file.")
    if args.dry_run:
        with tempfile.TemporaryDirectory(prefix="dils-check-", dir=parent) as temporary:
            return run_snakemake(values, fasta, Path(temporary), cores, dry_run=True)
    work.mkdir(mode=0o700)
    return run_snakemake(values, fasta, work, cores, dry_run=False)


def main(argv: list[str]) -> int:
    if argv and argv[0] == "web":
        parser = argparse.ArgumentParser(
            prog="./dils web",
            description="Open the DILS web interface in user mode by default.",
            epilog="Slurm CPU allocations are set by the administrator in streamlit/settings.yaml.",
        )
        parser.add_argument("--dev", action="store_true", help="Enable developer tools for this session")
        parser.add_argument("--cores", type=int, metavar="CPUS",
                            help="CPUs for local analyses (at least 2, default: 2 unless configured)")
        parser.add_argument("--port", type=int, default=8501, help="Local web port (default: 8501)")
        args = parser.parse_args(argv[1:])
        if not 1 <= args.port <= 65535:
            parser.error("--port must be between 1 and 65535")
        os.environ["DILS_WEB_DEV_MODE"] = "1" if args.dev else "0"
        os.environ.pop("DILS_WEB_CORES", None)
        if args.cores is not None:
            os.environ["DILS_WEB_CORES"] = str(args.cores)
        settings = load_settings()
        if settings.execution_mode == "local":
            local_cpus(settings)
        print(f"DILS web interface: http://127.0.0.1:{args.port}", flush=True)
        headless = "false" if os.environ.get("DILS_OPEN_BROWSER") == "1" else "true"
        os.chdir(ROOT)
        command = [
            "streamlit", "run", str(ROOT / "streamlit" / "app.py"),
            "--server.address=127.0.0.1", f"--server.port={args.port}",
            f"--server.headless={headless}", "--browser.gatherUsageStats=false",
        ]
        if not settings.local_dev_mode:
            command.append("--client.toolbarMode=viewer")
        os.execvp("streamlit", command)

    parser = argparse.ArgumentParser(prog="./dils", description="Run a DILS analysis from a YAML file.")
    parser.add_argument("yaml", metavar="YAML", type=Path)
    parser.add_argument("--cores", type=int, help="CPUs for Snakemake (default: 2 in light mode, 8 in standard mode)")
    parser.add_argument("--dry-run", action="store_true", help="Check settings without running the analysis")
    args = parser.parse_args(argv)
    code = run_analysis(args)
    return code if code >= 0 else 128 - code


if __name__ == "__main__":
    try:
        sys.exit(main(sys.argv[1:]))
    except (OSError, ValueError, yaml.YAMLError) as exc:
        sys.exit(f"DILS: {exc}")
    except KeyboardInterrupt:
        sys.exit(130)
