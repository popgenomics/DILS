# Reproducible native installation

The release lock targets Linux x86-64 with glibc. It pins the Python, R,
Snakemake and Streamlit package set used by the CLI and the web app. Use a
checkout that preserves executable bits and symbolic links.

## Create the environment

Install Micromamba and, from the DILS checkout, create an environment using
the explicit lock. It lists exact builds and checksums from conda-forge and Bioconda.

```bash
micromamba create -n dils -f envs/dils-linux-64.explicit.txt
```

For a new solve from the direct requirements, use
`micromamba create -n dils --strict-channel-priority -f environment.yml`.
A new solve can select different builds. The explicit lock is the reference
for the validated Linux runtime.

Provide these external requirements on the machine that runs Snakemake.

- **PyPy.** The active preprocessors and statistics calculators call `pypy`
  on PATH. The validation used PyPy 8.1.1 with Python 3.12.15. If your
  installation exposes only `pypy3`, provide a `pypy` launcher or symlink
  in a directory on PATH.
- **Native helpers.** `bin/msnsam` and `bin/RNAseqFGT` are relative symlinks
  to executable Linux x86-64 builds. The former links glibc and libm and the
  latter links glibc. The following section provides source build commands.
- **Host utilities.** Provide Bash, standard Unix file and text utilities, and
  `tar` with gzip support. For Slurm submission and status refresh, provide
  host `sbatch`, `sacct` and `scontrol`. A local CLI run or archive-only
  viewer session needs no scheduler.

```bash
micromamba run -n dils python --version
micromamba run -n dils Rscript --version
micromamba run -n dils snakemake --version
micromamba run -n dils streamlit --version
micromamba run -n dils pypy --version
test -x bin/msnsam && test -x bin/RNAseqFGT
```

## Build the native helpers from source

If the bundled executables cannot run on the target Linux host, use a C
compiler and the bundled sources. Build to a temporary directory first,
then install into the existing symlink targets in your checkout. The
`gnu89` flag accommodates legacy `msnsam` declarations.

```bash
build_dir=$(mktemp -d)
cc -std=gnu89 -O2 -o "$build_dir/msnsam" \
  msnsam/msnsam.c msnsam/rand1.c msnsam/streec.c -lm
cc -O2 -Wall -o "$build_dir/RNAseqFGT" \
  RNAseqFGT_src/RNAseqFGT.c RNAseqFGT_src/RNAseqFGT_seq_reading.c \
  RNAseqFGT_src/RNAseqFGT_analysis.c
install -m 755 "$build_dir/msnsam" msnsam/msnsam
install -m 755 "$build_dir/RNAseqFGT" RNAseqFGT_src/RNAseqFGT
```

Verify locally built helpers with the regression tests. Other platforms and
toolchains are outside the release's installation validation.
[msnsam source](../msnsam/clms) · [RNAseqFGT documentation](../RNAseqFGT_src/README.RNAseqFGT)

## Run Snakemake from the command line

Use one fresh external directory per run. Copy either YAML template to that
directory and edit it. Set `infile` and `config_yaml` to absolute paths, set
the population names to match the FASTA headers, and choose a unique
shell-safe `timeStamp`. Use working and input paths without whitespace or
shell metacharacters. The workflow recreates the directory named by
`timeStamp` and removes that directory after final archive creation. Keep
the original FASTA and YAML outside it.
[One-population YAML](../bin/example_config_1pop.yaml) · [Two-population YAML](../bin/example_config_2pop.yaml)

For example, from the repository root with a prepared one-population YAML:

```bash
repo="$PWD"
work=/path/to/work
micromamba run -n dils snakemake --snakefile "$repo/bin/Snakefile_1pop" \
  --directory "$work" --cores 2 --configfile "$work/run.yaml" --dry-run
```

Remove `--dry-run` to execute. For two populations, select `Snakefile_2pop`
and a two-population YAML. Set `lightMode: true` for the light workload.
Use at least two allocated CPUs in light mode and eight in standard mode to
match the workflows' R worker counts. A direct Snakemake run uses cores on
the current machine or inside the allocation that launches it. On a
shared filesystem, use Snakemake's `--latency-wait SECONDS` if visibility
lag exceeds the installed default of five seconds. Run a dry run before an
analysis and check resource needs for your input on the target system.

## Start Streamlit locally

From the repository root, copy `streamlit/settings.example.yaml` to
`streamlit/settings.yaml`. Set `runs_root` to an external writable
directory, leave FASTA retention enabled for validation, and size the Slurm
allocation for the intended run. Startup and the Results viewer also work
without local settings for archive-only use.

```bash
micromamba run -n dils streamlit run streamlit/app.py \
  --server.address=127.0.0.1 --server.port=8501
```

Open `http://127.0.0.1:8501`. For an archive-only first check, choose the
bundled historical results or upload `example/byWQxjtdnp.tar.gz`.
For submission, the server and its Slurm jobs need access to the same
repository and run files. Status refresh uses accounting first, then the
Slurm controller while its records remain available. Archives can be
downloaded independently of the scheduler state.
[Settings template](../streamlit/settings.example.yaml) · [Cluster deployment](cluster_deployment.md)

## Run automated regression tests

From the checkout, with the external tools available:

```bash
micromamba run -n dils python -m unittest discover -s tests -v
```

The suite includes native helpers, small simulation fixtures, synthetic
preprocessing, DAG checks, inference tests and mocked scheduler responses.
It runs without an active Slurm allocation. A clean-checkout smoke test
checks source layout and entry points with an existing runtime. A
clean-environment installation also creates a fresh prefix from the lock.
[Direct requirements](../environment.yml) · [Linux x86-64 lock](../envs/dils-linux-64.explicit.txt) · [Final validation](development/FINAL_VALIDATION.md)
