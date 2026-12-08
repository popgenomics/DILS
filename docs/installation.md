# Installing and running DILS

## 1. System requirements

DILS has been tested on 64-bit Linux computers with Intel or AMD processors.
These instructions are for Ubuntu on those computers. Run `uname -m` and
check that it prints `x86_64`. See the [validation report](development/FINAL_VALIDATION.md)
for the analyses tested.

Open a Bash terminal and install the download and editing tools:

```bash
sudo apt update
sudo apt install ca-certificates curl git tar bzip2 gzip xz-utils nano
```

You can view results or run a command-line analysis on your computer without
Slurm. Slurm is the scheduler that the web interface uses to submit analyses.
On a cluster, see [Running DILS from the command line](cluster_deployment.md#part-i-command-line).
For a shared web service, see [Deploying the DILS web interface](cluster_deployment.md#part-ii-web-interface).

## 2. Installing Micromamba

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

The commands below tell Bash to look for Micromamba in `$HOME/.local/bin`.
They also tell Micromamba to keep the installed software and downloaded
packages in `$HOME/.local/share/dils-micromamba`. These settings also apply
in new Bash terminals.

```bash
touch "$HOME/.bashrc"
grep -qxF 'export PATH="$HOME/.local/bin:$PATH"' "$HOME/.bashrc" ||
  printf '\n%s\n' 'export PATH="$HOME/.local/bin:$PATH"' >> "$HOME/.bashrc"
grep -qxF 'export MAMBA_ROOT_PREFIX="$HOME/.local/share/dils-micromamba"' "$HOME/.bashrc" ||
  printf '%s\n' 'export MAMBA_ROOT_PREFIX="$HOME/.local/share/dils-micromamba"' >> "$HOME/.bashrc"
source "$HOME/.bashrc"
micromamba --version
```

If you already use Micromamba, you can keep the folder where it stores your
software. The `micromamba run` commands in this guide select the DILS
software automatically.
[Micromamba installation reference](https://mamba.readthedocs.io/en/latest/installation/micromamba-installation.html)

## 3. Downloading DILS

Use Git to download the official DILS version `v2026.1`.

```bash
cd "$HOME"
git clone --branch v2026.1 https://github.com/popgenomics/DILS.git DILS-v2026.1
cd "$HOME/DILS-v2026.1"
git describe --tags --exact-match
```

Git may display the message “detached HEAD”. This is normal when you
download a specific version of DILS. [DILS v2026.1](https://github.com/popgenomics/DILS/releases/tag/v2026.1)

## 4. Installing the required software

Install the software required by DILS from the DILS directory.

```bash
cd "$HOME/DILS-v2026.1"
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

## 5. Checking your installation

From a new Bash terminal, run:

```bash
cd "$HOME/DILS-v2026.1"
micromamba run -n dils python --version
micromamba run -n dils Rscript --version
micromamba run -n dils snakemake --version
micromamba run -n dils streamlit --version
micromamba run -n dils pypy --version
test -x bin/msnsam && test -x bin/RNAseqFGT && echo "Both DILS executables are present"
```

Opening the example archive in the next section checks the web interface.
A dry run in [section 7](#run-snakemake-from-the-command-line) checks your
analysis settings and input paths without running the analysis.

<a name="start-streamlit-locally"></a>

## 6. Running DILS with the web interface

Streamlit runs the DILS web interface. Start it from the DILS directory:

```bash
cd "$HOME/DILS-v2026.1"
micromamba run -n dils streamlit run streamlit/app.py \
  --server.address=127.0.0.1 --server.port=8501
```

Open [http://127.0.0.1:8501](http://127.0.0.1:8501) in your browser. Select
**Results viewer** and choose the bundled example or upload an existing
DILS `.tar.gz` archive. You do not need to extract the archive. To stop
Streamlit, press **Ctrl+C** in the terminal where you started it.

Viewing archives needs no scheduler or local DILS settings. To submit an
analysis through **Submit DILS analysis**, use a deployment connected to
Slurm. [Web deployment guide for administrators](cluster_deployment.md#part-ii-web-interface)

<a name="run-snakemake-from-the-command-line"></a>

## 7. Running DILS from the command line

Snakemake runs the DILS analysis steps in order. It reads your settings
from a YAML text file. For your own data, start with the template for the
number of populations you want to analyse. If your cluster uses Slurm,
follow the [cluster command-line instructions](cluster_deployment.md#part-i-command-line)
to submit the analysis.

```bash
repo="$HOME/DILS-v2026.1"
work="$HOME/dils-analyses/my-analysis"
populations=1  # Use 2 for a two-population analysis.
mkdir -p "$HOME/dils-analyses"
mkdir "$work" &&
  cp "$repo/bin/example_config_${populations}pop.yaml" "$work/run.yaml" &&
  nano "$work/run.yaml"
```

Use a new working directory for each analysis. If `mkdir "$work"` reports
that the directory already exists, choose another name before copying or
editing files. Set the following values in `run.yaml`:

- Set `infile` to the full path of your aligned FASTA and `config_yaml`
  to the full path of `run.yaml`. Both paths should start with `/`.
  Avoid spaces or special characters.
- Set `nameA` and, for two populations, `nameB` to the exact names in the
  FASTA headers. Set `nameOutgroup` to the outgroup name or `NA`.
- Set `region` to `coding` or `noncoding`. Review the filtering thresholds,
  mutation and recombination settings, and prior bounds for your dataset.
- Set `lightMode: true` for a pilot analysis, or `lightMode: false` for
  standard mode. Give `timeStamp` a new name using letters, digits and
  underscores. DILS uses this name for its results directory and archive.

**Keep the only copies of your FASTA, YAML, and earlier results outside the
directory named by `timeStamp`.** DILS recreates that directory when
preprocessing starts and removes it after creating the final archive.

Choose the workflow that matches the YAML file. These commands check the
settings for a light-mode analysis with two CPUs.

```bash
# One population
micromamba run -n dils snakemake --snakefile "$repo/bin/Snakefile_1pop" \
  --directory "$work" --cores 2 --configfile "$work/run.yaml" --dry-run

# Two populations
micromamba run -n dils snakemake --snakefile "$repo/bin/Snakefile_2pop" \
  --directory "$work" --cores 2 --configfile "$work/run.yaml" --dry-run
```

Run only the command that matches your analysis. Remove `--dry-run` when
you are ready to start. R uses two CPUs in light mode and eight in standard
mode. Allow at least that many CPUs. Set `--cores` within
the CPUs available on your computer or allocated by your cluster. The final
`<timeStamp>.tar.gz` appears in the working directory.
[Analysis settings and interpretation](user_manual.md)

## 8. Running your first analysis

The bundled Mytilus alignment contains the Darling and Lighthouse
populations. The archive expands to about 2.1 GiB. Allow additional space
for analysis files, and use the bundled results archive if you only want
to explore the viewer.

In the block below, run the commands through `mkdir "$work"` first. Continue
only if it creates a fresh directory.

```bash
repo="$HOME/DILS-v2026.1"
work="$HOME/dils-analyses/mytilus-example"
mkdir -p "$HOME/dils-analyses"
mkdir "$work"
```

Extract the FASTA and prepare the supplied settings for a light-mode
analysis of coding sequences without an outgroup. The commands below
keep the example's scientific settings.

```bash
tar -xJf "$repo/example/mytilus_renamed.tar.xz" -C "$work"
cp "$repo/example/DarlingLighthouseSFS.yaml" "$work/run.yaml"
sed -i -e "s|^infile:.*|infile: $work/mytilus_renamed.fas|" \
  -e "s|^config_yaml:.*|config_yaml: $work/run.yaml|" \
  -e 's|^timeStamp:.*|timeStamp: mytilus_light|' "$work/run.yaml"
micromamba run -n dils snakemake --snakefile "$repo/bin/Snakefile_2pop" \
  --directory "$work" --cores 2 --configfile "$work/run.yaml" --dry-run
```

Remove `--dry-run` to run the full example. The release validation used a
24-locus subset of these populations, so allow more time and storage for the
full alignment. When the run finishes, open `mytilus_light.tar.gz` in
**Results viewer**. For your own analyses, replace the example population
names, paths, and scientific settings as described in section 7.

## 9. Updating DILS

Check the [official releases](https://github.com/popgenomics/DILS/releases).
Keep your existing analyses and install a newer release in a separate
directory and environment. Enter the version, including the initial
`v`, when prompted:

```bash
read -r -p "Official release tag: " dils_version
git clone --branch "$dils_version" https://github.com/popgenomics/DILS.git "$HOME/DILS-$dils_version"
cd "$HOME/DILS-$dils_version"
micromamba create -n "dils-$dils_version" -f envs/dils-linux-64.explicit.txt
```

Check the new release's instructions for the file listing its software
versions and for the PyPy version to use.
Use the new environment name in your launch commands. Keep the software
version, YAML, original FASTA and results archive for each analysis.
[Reproducibility and compatibility](../RELEASE_NOTES.md#compatibility-and-reproducibility)

## 10. Troubleshooting

| Problem | What to check |
| --- | --- |
| `micromamba: command not found` | Open a new Bash terminal or run `source "$HOME/.bashrc"`. Check that `"$HOME/.local/bin/micromamba" --version` works. |
| Micromamba cannot find `dils` | Check `echo "$MAMBA_ROOT_PREFIX"` for the folder where Micromamba stores its software. Run `micromamba env list` to check the environment name. |
| A required program or package is missing | Run the checks in section 5. Start DILS with `micromamba run -n dils` so it uses the intended software. |
| Download or installation fails | Check the download address, internet connection or proxy settings, and available disk space. Use the software list from the same DILS release. On a shared computer, ask the administrator whether it can download the required packages. |
| Streamlit opens but cannot submit | Viewing results works locally. Submission needs a configured Slurm installation. |
| The browser cannot connect | Keep Streamlit running and open the address shown in the terminal. If port 8501 is in use, restart on another port and use that port in the address. |
| Snakemake reports a missing input | Check the full paths to the FASTA and YAML files. If no loci pass the filters, review the error and the [filtering options](user_manual.md#6-filtering-options). |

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
cd "$HOME/DILS-v2026.1"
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

If you are diagnosing a problem or checking changes to DILS, run the test
suite from the repository root. It includes small simulation tests and
does not require a Slurm allocation.

```bash
micromamba run -n dils python -m unittest discover -s tests -v
```
