# Installing and running DILS

<a name="1-system-requirements"></a>

## Before you start

DILS has been tested on 64-bit Linux computers with Intel or AMD processors.
Allow at least 6 GiB of free space for installation, plus space for your
data and results. The supplied PyPy requires glibc 2.28 or later.
[v2026.2 validation](releases/v2026.2.md#validation-and-scope)
· [Earlier validation](development/FINAL_VALIDATION.md)

Snakemake organizes the steps of an analysis. Slurm manages computing
resources on a cluster. Slurm is optional, and the DILS installer never
installs it. On a cluster, use the Slurm installation provided by your
institution if it has one. [Running DILS from the command line on a cluster](cluster_deployment.md#part-i-command-line)
· [Deploying a shared web service](cluster_deployment.md#part-ii-web-interface)

<a name="3-downloading-dils"></a>

## Downloading and installing DILS

On Ubuntu, you need Git to download DILS. The installer uses Bash, curl,
CA certificates, tar, gzip, bzip2 and standard Linux utilities. A minimal
Ubuntu installation may lack `bzip2`. Install it if needed:

```bash
sudo apt install bzip2
```

Ask your administrator to install missing system tools if needed. Run the
DILS installer as an ordinary user. Start in a directory whose path has
no spaces or special characters:

```bash
git clone https://github.com/popgenomics/DILS.git
cd DILS
bash install.sh
./dils web
```

If you already downloaded DILS, open a terminal in its directory and
start with `bash install.sh`.

You can run these commands from Bash or Zsh. The installer stores the
software in `.dils-runtime/` inside the DILS directory. It uses the
[software version list](../envs/dils-linux-64.explicit.txt) for Python, R
and the other packages and installs PyPy 8.1.1 separately. DILS includes
compiled versions of `msnsam` and `RNAseqFGT`. The installer checks the
downloads, both programs and the R packages. If installation is interrupted,
run `bash install.sh` again from the same directory.

For an earlier release, follow the instructions that came with that
version. [DILS v2026.1](https://github.com/popgenomics/DILS/releases/tag/v2026.1)

<a name="5-checking-your-installation"></a>

## Checking your installation

Run `./dils --help` from the DILS directory to see the launch commands.
`./dils --version` shows the version and date recorded in `VERSION`.
A version ending in `-dev` identifies unpublished development code and
shows the date of the release it is based on.
Open the bundled results archive in the web interface to check the viewer.
Use `--dry-run` with an analysis file to check the settings without running
the analysis.

<a name="6-running-dils-with-the-web-interface"></a>
<a name="start-streamlit-locally"></a>

## Running DILS with the web interface

From the DILS directory, run:

```bash
./dils web
```

Open [http://127.0.0.1:8501](http://127.0.0.1:8501) if the browser does not
open automatically. Choose **Submit DILS analysis** to start a local analysis
or **Results viewer** to open an existing DILS `.tar.gz` archive. You can
open the archive directly.

`./dils web` starts in user mode even if an older settings file enables
developer tools. For local use, add `--dev` to show these tools. Restart
without `--dev` to return to user mode.

For local analyses, DILS uses up to two CPUs by default, or the number set
by `default_cpus` in `streamlit/settings.yaml`. Add `--cores` to override
that value for the current web session. The limit covers the whole analysis.
Choose at least one CPU and stay within the number available to DILS. You can
combine the launcher options, for example `./dils web --dev --cores 8 --port 8502`.

For Slurm deployments, the administrator sets CPU and memory resources in
`streamlit/settings.yaml` and controls whether `--dev` is available. The
launcher leaves the settings file untouched. Run `./dils web --help` to
see all options.

If DILS asks you to choose an execution mode, open `streamlit/settings.yaml`
and add one line at the top level. Use `execution_mode: local` to run on
this computer or `execution_mode: slurm` to keep using a configured Slurm
cluster. Save the file and restart DILS. For a shared service, ask the
administrator to make this change.

Once a local web analysis starts, you can refresh the page, close the browser,
or press **Ctrl+C** in the terminal to stop the DILS web interface. The
analysis keeps running. Restart DILS and select **Existing runs** to check
progress and download your results. The status updates automatically while
the status page is open. If another analysis was still running when you
prepared a run, you can start the prepared run here once the other one finishes.

Keep your computer running. Suspending it pauses the calculations, while
shutting it down or restarting it interrupts the analysis.

<a name="7-running-dils-from-the-command-line"></a>
<a name="run-snakemake-from-the-command-line"></a>

## Running DILS from the command line

Start with the [one-population YAML](../bin/example_config_1pop.yaml) or
[two-population YAML](../bin/example_config_2pop.yaml). Save a copy in a
directory for your analyses. Set `nspecies` to 1 or 2 to match the
template, and set `infile` to the path of your aligned FASTA. A relative
FASTA path starts from the directory containing the YAML. DILS sets
`config_yaml` in a separate copy and keeps your original YAML and FASTA.
Use a path without spaces or special characters for the directory
containing the YAML.

Match `nameA`, `nameB` (when applicable) and `nameOutgroup` to the FASTA
headers. Use `NA` when you have no outgroup. Give `timeStamp` a new name
using letters, numbers, underscores or hyphens. Check the region type,
filtering options, rates and prior bounds for your data.
[Analysis settings and interpretation](user_manual.md)

```bash
./dils my_analysis.yaml
./dils my_analysis.yaml --cores 8
```

Add `--dry-run` to check the settings without running the analysis.
DILS chooses the workflow from `nspecies`. Both light and standard analyses
default to two CPUs. Use `--cores` to set the total budget, which must fit
the CPUs available to the process or granted by Slurm. You can run either mode
with one CPU. With more CPUs, simulations can run concurrently and random
forests can use multiple CPUs. Light mode reduces the scientific workload.
Allow enough RAM for the reference tables, especially for standard analyses.

DILS creates `<timeStamp>.dils-run/` beside the YAML. Find
`<timeStamp>.tar.gz` there once the run finishes. If a run fails, check
`snakemake.log` and any intermediate files left in that directory. If you
start again, use a different `timeStamp` to keep the previous run.

<a name="8-running-your-first-analysis"></a>

## Running your first analysis

The bundled Mytilus alignment contains the Darling and Lighthouse
populations. The archive expands to about 2.1 GiB. Allow additional space
for analysis files, or use the bundled results archive to explore the
viewer without running an analysis.

From the DILS directory, create a fresh directory for the example. If
`mkdir` reports that it exists, choose another name before continuing.

```bash
work="$HOME/dils-analyses/mytilus-example"
mkdir -p "$(dirname "$work")"
mkdir "$work"
```

Extract the FASTA and prepare the supplied settings for the light-mode
analysis of coding sequences without an outgroup:

```bash
tar -xJf example/mytilus_renamed.tar.xz -C "$work"
cp example/DarlingLighthouseSFS.yaml "$work/run.yaml"
sed -i -e 's|^infile:.*|infile: mytilus_renamed.fas|' \
  -e 's|^timeStamp:.*|timeStamp: mytilus_light|' "$work/run.yaml"
./dils "$work/run.yaml" --dry-run
```

Remove `--dry-run` to run the example. The release validation used a
24-locus subset of these populations, so allow more time and storage for the
full alignment. When the run finishes, open `mytilus_light.tar.gz` from
`mytilus_light.dils-run/` in **Results viewer**.

<a name="9-updating-dils"></a>

## Updating DILS

Check the [official releases](https://github.com/popgenomics/DILS/releases)
and install the chosen version in a separate directory, following its
instructions. Keep the software version, YAML, original FASTA and results
archive for each analysis.
[Reproducibility and compatibility](../RELEASE_NOTES.md#compatibility-and-reproducibility)

## Uninstalling DILS

These steps apply to the automated installation introduced in v2026.2.
Wait for your analyses to finish, then stop Streamlit. Stopping Streamlit
alone does not stop local analyses that are still running.

- Remove only `.dils-runtime/` inside the DILS directory to uninstall the
  dedicated software and keep the source code and analysis results.
- Remove the entire DILS directory to delete everything stored inside it.
  Before deleting it, copy any FASTA files, YAML settings, logs and results
  archives you want to keep to a directory outside DILS.

You can do this with your file manager. You do not need `sudo`. System
Python, system R, Slurm, personal shell settings and unrelated Micromamba
environments are unaffected.

<a name="10-troubleshooting"></a>

## Troubleshooting

| Problem | What to check |
| --- | --- |
| The installer reports missing tools | On Ubuntu, common requirements are `bash`, `ca-certificates`, `curl`, `tar`, `bzip2`, `gzip`, `coreutils`, `libc-bin`, `awk` and `util-linux`. Ask the system administrator if you cannot install them yourself. Use `xz-utils` to extract the bundled alignment. |
| A download or installation fails | Check the internet connection or proxy settings, free space and storage quota. Run `bash install.sh` again after correcting the problem. |
| An existing directory blocks an analysis | Set a new `timeStamp` to keep the previous run. |
| The browser cannot connect | Keep Streamlit running and open the address shown in the terminal. If port 8501 is in use, try `./dils web --port 8502`. |
| Existing web settings need an execution mode | Set `execution_mode: slurm` to keep submitting to a configured cluster, or `execution_mode: local` to run on the web server itself. [Web deployment guide](cluster_deployment.md#part-ii-web-interface) |
| The analysis reports missing input or no retained loci | Check the YAML and FASTA paths and review the [filtering options](user_manual.md#6-filtering-options). |

For help with installation or analysis settings, see the
[DILS discussion group](https://groups.google.com/g/dils---demographic-inferences-with-linked-selection).

## Advanced installation

Use the following instructions if you need to supply the software yourself.
Use the direct Snakemake or Streamlit commands for that setup. The `./dils`
launcher uses the software installed inside the DILS directory by
`bash install.sh`.

<a name="2-installing-micromamba"></a>

### Installing Micromamba manually

Micromamba installs software into a separate directory called an environment.
This keeps the DILS versions of Python, R, and other software separate from
your system software. We recommend Micromamba to install the versions used
to test DILS. DILS can also use equivalent software already installed
on your system.

Download Micromamba from its official site and install it for your account.

```bash
dils_downloads=$(mktemp -d)
curl -fL https://micro.mamba.pm/api/micromamba/linux-64/latest \
  -o "$dils_downloads/micromamba.tar.bz2"
tar -xjf "$dils_downloads/micromamba.tar.bz2" -C "$dils_downloads" bin/micromamba
mkdir -p "$HOME/.local/bin"
install -m 755 "$dils_downloads/bin/micromamba" "$HOME/.local/bin/micromamba"
```

Run these commands in Bash or Zsh. They tell the terminal where to find
Micromamba and where to keep its software and downloads.

```bash
export PATH="$HOME/.local/bin:$PATH"
export MAMBA_ROOT_PREFIX="$HOME/.local/share/dils-micromamba"
micromamba --version
```

Run the two `export` commands again in each new terminal before using DILS.
If you already use Micromamba, set `MAMBA_ROOT_PREFIX` to the folder where
it keeps your software. These steps do not require editing your shell
configuration or activating an environment by hand.
[Micromamba installation reference](https://mamba.readthedocs.io/en/latest/installation/micromamba-installation.html)

<a name="4-installing-the-required-software"></a>

### Installing the required software manually

Install the software required by DILS from the DILS directory.

```bash
cd "$HOME/DILS"
micromamba create -n dils -f envs/dils-linux-64.explicit.txt
```

This installs Python, R, the scientific packages, Snakemake and Streamlit.
The [lock file](../envs/dils-linux-64.explicit.txt) lists the exact software
versions used to test DILS. Micromamba installs them from conda-forge and
Bioconda. DILS includes compiled versions of `msnsam` and `RNAseqFGT`, so
you normally do not need to install them separately. If you already have
an environment named `dils` that you want to keep, choose a new name and
use it in place of `dils` throughout this guide.

Install PyPy separately. DILS uses PyPy to read FASTA alignments and
calculate summary statistics. It looks for the command `pypy`. The commands
below install PyPy 8.1.1 with Python 3.12.15, the version used in validation.
If you already have this installation, keep it and check that `pypy` is
available before continuing.

```bash
dils_downloads=$(mktemp -d)
curl -fL https://downloads.python.org/pypy/pypy3.12-v8.1.1-linux64.tar.gz \
  -o "$dils_downloads/pypy.tar.gz"
mkdir -p "$HOME/.local/opt" "$HOME/.local/bin"
tar -xzf "$dils_downloads/pypy.tar.gz" -C "$HOME/.local/opt"
ln -s "$HOME/.local/opt/pypy3.12-v8.1.1-linux64/bin/pypy3" "$HOME/.local/bin/pypy"
```

If a command named `pypy` already exists in `$HOME/.local/bin`, see
[Troubleshooting](#10-troubleshooting) before replacing it.
[Official PyPy downloads](https://pypy.org/download.html)

### Running with manually installed software

Run the two `export` commands from the manual Micromamba instructions
in each new terminal. Then run the tools with `micromamba run -n dils`.
For example, start Streamlit from the DILS directory:

```bash
micromamba run -n dils streamlit run streamlit/app.py \
  --server.address=127.0.0.1 --server.port=8501
```

For direct Snakemake use, put the input files and YAML outside the
directory named by `timeStamp`. The workflow recreates that directory
and removes it after making the archive. Use a fresh working directory,
set absolute paths for `infile` and `config_yaml` in the YAML, and select
the Snakefile for the number of populations. This example checks a
two-population light-mode analysis. Remove `--dry-run` when you are ready
to start.

```bash
repo="$HOME/DILS"
work="$HOME/dils-analyses/my-analysis"
micromamba run -n dils snakemake --snakefile "$repo/bin/Snakefile_2pop" \
  --directory "$work" --cores 2 --configfile "$work/run.yaml" --dry-run
```

### PyPy is installed as `pypy3`

Run `command -v pypy3` and `pypy3 --version`. If it is the Python 3
interpreter you want to use, add the name DILS expects:

```bash
pypy3_path=$(command -v pypy3)
test -x "$pypy3_path" && ln -s "$pypy3_path" "$HOME/.local/bin/pypy"
micromamba run -n dils pypy --version
```

If `ln` reports that `pypy` already exists, inspect it with
`ls -l "$HOME/.local/bin/pypy"` before changing anything.

### Compiling msnsam and RNAseqFGT

Use this step only if the supplied programs cannot run on your Linux
computer. The compiled programs require a compatible version of glibc,
a standard Linux library. The names under `bin/` point to the compiled
programs in their source directories. Check the files and the libraries
they require before compiling new copies.

```bash
sudo apt install file
cd "$HOME/DILS"
file -L bin/msnsam bin/RNAseqFGT
ldd bin/msnsam
ldd bin/RNAseqFGT
```

To compile fresh copies:

```bash
sudo apt install build-essential
dils_build=$(mktemp -d)
cc -std=gnu89 -O2 -o "$dils_build/msnsam" \
  msnsam/msnsam.c msnsam/rand1.c msnsam/streec.c -lm
cc -O2 -Wall -o "$dils_build/RNAseqFGT" \
  RNAseqFGT_src/RNAseqFGT.c RNAseqFGT_src/RNAseqFGT_seq_reading.c \
  RNAseqFGT_src/RNAseqFGT_analysis.c
test -x "$dils_build/msnsam" && test -x "$dils_build/RNAseqFGT" &&
  install -m 755 "$dils_build/msnsam" msnsam/msnsam &&
  install -m 755 "$dils_build/RNAseqFGT" RNAseqFGT_src/RNAseqFGT
```

### Running automated tests

From the DILS directory, use the installed Python to run the test suite.
It includes small simulation tests and works without Slurm.

```bash
export PATH="$PWD/.dils-runtime/bin:$PWD/.dils-runtime/mamba/envs/dils/bin:$PATH"
python -m unittest discover -s tests -v
```
