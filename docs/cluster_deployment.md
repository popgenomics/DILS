# Installing and running DILS on a computing cluster

<a name="installing-dils-on-a-computing-cluster"></a>

Researchers can install DILS in their own directory and run analyses from
an ordinary cluster account. The web interface is optional. [Part I](#part-i-command-line)
explains personal use. [Part II](#part-ii-web-interface) is for administrators
who want to offer DILS as a shared web service.

<a name="part-i-command-line"></a>

## Part I — Running DILS from the command line

### 1. Requirements for command-line use

You need a cluster account and permission to submit jobs to Slurm. DILS
runs Snakemake within one compute-node allocation. The individual steps
of the analysis run on that node and are not submitted separately to
other nodes. Run analyses on compute nodes. Use a login node for an
analysis only if your cluster explicitly permits it.

You can install DILS independently of other researchers. You do not need
Streamlit, a web server or a dedicated service account. You do not need
administrator privileges if the required software can be installed or
accessed through your own account. The supplied software and compiled
programs were tested on 64-bit Linux computers with Intel or AMD processors.
Check that the compute node can read your installation and read and write
your analysis files.

### 2. Installing DILS in your personal directory

Use your home directory or a personal project directory approved by your
cluster. Check your storage quota and follow site rules for downloading
software. The example below assumes you installed DILS and Micromamba
in the locations given in the installation guide.

1. Check that Bash, Git, `curl` and `tar` with gzip and bzip2 support are
   available. Use the cluster's software modules if needed, or ask which
   tools and download locations your site provides. Skip the Ubuntu
   `sudo apt` commands when you are working under a cluster account.
2. Follow [Installing Micromamba](installation.md#2-installing-micromamba).
   Its commands install it in `$HOME/.local/bin` and set
   `$HOME/.local/share/dils-micromamba` as the place to keep the installed
   software and downloads. If you choose another location, use it in the
   Slurm script as well.
3. Follow [Downloading DILS](installation.md#3-downloading-dils) to place
   the DILS source in `$HOME/DILS`. Then follow
   [Installing the required software](installation.md#4-installing-the-required-software)
   to create the `dils` software environment and install PyPy in your own
   directory. DILS calls PyPy as `pypy`.
4. Follow [Checking your installation](installation.md#5-checking-your-installation).
   Confirm that the paths to DILS, Micromamba and PyPy will also be
   available on a compute node. If the cluster provides any of these
   programs through modules, load the necessary modules in the batch script.

### 3. Preparing an analysis

Prepare an aligned [FASTA file](user_manual.md#4-fasta-input-format) with
population names in the headers. Use a fresh working directory in a
location where compute nodes can read and write, such as a personal
project or scratch directory. The following commands show a directory in
your home folder. Change `work` if your cluster uses a different location.

```bash
repo="$HOME/DILS"
work="$HOME/dils-analyses/my-analysis"
populations=1  # Use 2 for a two-population analysis.
mkdir -p "$(dirname "$work")"
mkdir "$work" &&
  cp "$repo/bin/example_config_${populations}pop.yaml" "$work/run.yaml"
```

If the working directory already exists, choose another name. Open
`run.yaml` in your text editor and set the following values:

- `infile` is the full path of the FASTA file, and `config_yaml` is the
  full path of `run.yaml`. Both files must be accessible on the compute
  node. Avoid spaces and special characters in these paths.
- Set `nspecies` to 1 or 2 to match the template and workflow. Set
  `nameA` and, for two populations, `nameB` to the names in the FASTA
  headers. Set `nameOutgroup` to the outgroup name or `NA`.
- Set `region` to `coding` or `noncoding`. Review the filtering thresholds,
  rates and prior bounds in the [user manual](user_manual.md#5-analysis-configuration).
- Use `lightMode: true` for a pilot analysis, or `lightMode: false` for
  standard mode. Give `timeStamp` a new name using letters, digits and
  underscores, such as `my_dils_run`.

Keep the FASTA, YAML, batch script and previous results outside the
subdirectory named by `timeStamp`. DILS recreates that subdirectory when
preprocessing starts and removes it after creating the archive.

### 4. Submitting an analysis with Slurm

Save the following script as `run_dils.sh` in the working directory.
The example requests one node, two CPUs, 8 GiB of memory and a four-hour
time limit. These are illustrative values. Use at least two CPUs in
light mode and eight in standard mode to match the workflows' R worker
counts. Choose memory and time limits for your dataset and cluster
policy. If your site requires an account or partition, add the appropriate
`#SBATCH` lines before the shell commands.

```bash
#!/usr/bin/env bash
#SBATCH --job-name=dils
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=2
#SBATCH --mem=8G
#SBATCH --time=04:00:00
#SBATCH --output=dils-%j.out
#SBATCH --error=dils-%j.err

set -euo pipefail

# Use the directory from which you submitted the job.
cd "${SLURM_SUBMIT_DIR:?Submit this script from your analysis directory}"

# Use the same software location as at installation.
export PATH="$HOME/.local/bin:$PATH"
export MAMBA_ROOT_PREFIX="$HOME/.local/share/dils-micromamba"
repo="$HOME/DILS"

# Set 1 or 2 to match nspecies in run.yaml.
populations=1

# Give Snakemake exactly the number of CPUs Slurm requested for this task.
micromamba run -n dils snakemake \
  --snakefile "$repo/bin/Snakefile_${populations}pop" \
  --cores "${SLURM_CPUS_PER_TASK:?Set --cpus-per-task in the Slurm script}" \
  --configfile "$PWD/run.yaml"
```

If you want to check the settings without running the analysis, add
`--dry-run` to the final command before submitting the script. Remove it
for the analysis itself. From the directory containing `run.yaml` and
`run_dils.sh`, submit the script and note the job number printed by Slurm.

```bash
cd "$work" && sbatch run_dils.sh
```

[Slurm submission options](https://slurm.schedmd.com/sbatch.html)

### 5. Monitoring your analysis

Use the job number returned by `sbatch` to see whether Slurm is waiting
for resources or running the job.

```bash
printf 'Slurm job number: '
read -r dils_job_id
squeue --jobs="$dils_job_id"
```

Read `dils-<job number>.out` and `dils-<job number>.err` in the working
directory to check progress or investigate errors. A job that disappears
from `squeue` may have finished, failed or been cancelled. If your cluster
provides Slurm accounting, check the outcome and elapsed time with:

```bash
sacct --jobs="$dils_job_id" --format=JobID,State,ExitCode,Elapsed
```

To cancel the analysis, check the job number and run:

```bash
scancel "$dils_job_id"
```

[Slurm queue](https://slurm.schedmd.com/squeue.html) ·
[Slurm accounting](https://slurm.schedmd.com/sacct.html) ·
[Cancelling a job](https://slurm.schedmd.com/scancel.html)

### 6. Retrieving and exploring results

After successful completion, look for `<timeStamp>.tar.gz` in the
working directory. For example, `timeStamp: my_dils_run` produces
`my_dils_run.tar.gz`. Keep the archive, FASTA, YAML and logs together
for future reference.

Use your site's file transfer service, or run the commands below from a
terminal on your own computer if your cluster allows `scp`. Use the host
your site specifies for file transfers and enter the full path to the
archive on the cluster.

```bash
printf 'Cluster login (username@hostname): '
read -r dils_cluster_login
printf 'Full path to the results archive on the cluster: '
read -r dils_archive
scp "$dils_cluster_login:$dils_archive" .
```

To explore the archive on your own computer, follow [Running DILS with
the web interface](installation.md#start-streamlit-locally) and open it
in **Results viewer**. Viewing the archive requires no Slurm connection.

<a name="part-ii-web-interface"></a>

## Part II — Deploying the DILS web interface

This part is for administrators setting up a shared DILS web service.
It is separate from the personal command-line installation in Part I.

### 1. Requirements

Set up DILS on a host that can run Streamlit and submit jobs to an existing
Slurm installation. Use a dedicated service account with permission to
submit and inspect its own jobs. DILS sends one batch job per analysis.
Snakemake runs all analysis steps inside that Slurm allocation.

Both the web server and the compute node need access to the DILS files
and the analysis directory at the same paths. The compute node also needs
the software required by DILS, including PyPy and the two supplied
compiled programs.
Provide the Slurm commands `sbatch`, `sacct` and `scontrol` on the web
server. DILS was tested on 64-bit Linux computers with Intel or AMD
processors, using one compute node per Slurm job. Public deployment,
authentication, isolation between users and jobs spanning multiple nodes
were not tested. [Installation guide](installation.md) ·
[Streamlit submission validation](development/STREAMLIT_SLURM_VALIDATION.md)

### 2. Installing DILS

As the service account, follow [sections 2–5 of the installation guide](installation.md#2-installing-micromamba)
to download DILS and check the installation. Install the software
versions required by DILS using Micromamba. Install PyPy where Slurm jobs
can run it as `pypy`. Use the same software versions for the web server
and the analyses. After preparing the settings, you can give the service
account read-only access to the DILS directory.

From the DILS directory, copy the example settings once and edit the copy:

```bash
cd "$HOME/DILS"
cp -n streamlit/settings.example.yaml streamlit/settings.yaml
nano streamlit/settings.yaml
```

Set `execution_mode: slurm` to submit to Slurm. Also set `runs_root`,
`local_dev_mode`, the CPU and memory requests, and your retention policy.
The relative paths `bin`, `bin/Snakefile_1pop` and
`bin/Snakefile_2pop` normally stay as supplied. DILS looks for them in its
installation directory. Keep `sbatch_executable: sbatch`,
`sacct_executable: sacct` and `snakemake_executable: snakemake` unless your
site uses a different command or script. The [settings template](../streamlit/settings.example.yaml)
lists all options.

<a name="8-slurm-submission-behavior"></a>

### 3. Connecting DILS to Slurm

Streamlit calls `sbatch` from the analysis's `work/` directory and submits
the Snakemake command with `--wrap`. The output and error logs go to
`logs/slurm/` outside the results directory. They remain available
after DILS creates the archive. The service account needs permission to
submit jobs to the chosen account and partition.

If site policy requires explicit account or partition options, put those
options in a local submission script. For example, save this script outside
the repository, replace the uppercase values with your site's names, and
make it executable with `chmod +x`:

```bash
#!/usr/bin/env bash
exec sbatch --account=PROJECT_ACCOUNT --partition=PARTITION "$@"
```

Set `sbatch_executable` to the absolute path of that script. Keep the
arguments supplied by DILS, including its request for one task, the CPU
and memory requests, and the log paths.

If Slurm cannot find the software required by DILS, set
`snakemake_executable` to a local script that starts Snakemake with the
right software. For the paths in the installation guide, use this script.

```bash
#!/usr/bin/env bash
export PATH="$HOME/.local/bin:$PATH"
exec "$HOME/.local/bin/micromamba" -r "$HOME/.local/share/dils-micromamba" \
  run -n dils snakemake "$@"
```

Make it executable, set `snakemake_executable` to its absolute path and
adapt the paths if your software lives elsewhere. Confirm that the node
can run `pypy`, `Rscript`, and the compiled programs in `bin/`. If newly
created files take more than five seconds to become visible on the shared
filesystem, add Snakemake's `--latency-wait SECONDS` option to the script.
Check that the web server and compute node see the same files at the same
paths.

### 4. Configuring CPU and memory resources

Edit these keys in `streamlit/settings.yaml`:

```yaml
default_cpus: 2
default_memory_gb: 8
```

This example requests two CPUs per task and `--mem=8G` for the whole
allocation. DILS passes the CPU count to Snakemake. Users do not set these
values in the web interface, which uses light mode. Allow at least two
CPUs because R uses two CPUs in light mode. Choose memory and
time limits for your datasets and cluster policy. The example allocation
was used for a small one-population validation and is not a general
resource estimate.

### 5. Choosing where analyses are stored

Set `runs_root` to an absolute path outside the repository. Create that
directory with permissions that let the service account and its Slurm
jobs read and write there. Restrict other users' access to the data. Use
paths without spaces or special characters.

```yaml
execution_mode: slurm
runs_root: /path/to/shared/dils_runs
local_dev_mode: false
delete_uploaded_fasta_after_completion: false
notifications_enabled: false
```

Replace the example path with a site directory visible to both the server
and the compute node. If the server sets the environment variable
`DILS_RUNS_ROOT`, DILS uses that location instead of `runs_root`. Check
it if analyses appear in an unexpected location.

For each analysis, `input/` holds the FASTA copy, `config/` holds its YAML,
`logs/slurm/` holds the Slurm logs, and `work/` contains the final
`<run_id>.tar.gz` archive. Allow space for uploads, intermediate files,
archives and logs from concurrent analyses. Set quotas and retention
according to local policy.

### 6. Starting the web server

Start Streamlit from the DILS directory under the service account. If the
reverse proxy runs on the same host, use `127.0.0.1` to restrict direct
access to Streamlit to the server itself.

```bash
cd "$HOME/DILS"
micromamba run -n dils streamlit run streamlit/app.py \
  --server.address=127.0.0.1 --server.port=8501
```

Open the configured site address in your browser. For local testing, the
address is `http://127.0.0.1:8501`. Press **Ctrl+C** to stop a server started
in the foreground. For a permanent service, use your site's service
manager and set its working directory to the DILS directory. Make sure
the service can find Micromamba and PyPy. It may start without reading
the settings from your terminal.

The repository's `.streamlit/config.toml` currently sets
`server.maxUploadSize` to 10240 megabytes. For a site-specific value, add
`--server.maxUploadSize VALUE` to the launch command. Set compatible
request size and timeout limits at the reverse proxy or web gateway.
Check them using representative FASTA uploads. [Streamlit configuration](https://docs.streamlit.io/develop/api-reference/configuration/config.toml)

### 7. User authentication and security

Set `local_dev_mode: false` for a deployment. This hides global run
browsing and developer tools. It does not provide sign-in, user ownership
or per-user access controls. Slurm sees submissions as jobs of the
service account.

For access beyond a trusted local session, use an institutional gateway
or reverse proxy with authentication and HTTPS. The proxy must support
WebSocket connections, which Streamlit uses to communicate with the
browser. Keep the Streamlit port accessible only to the proxy or trusted
administrators so users cannot bypass the site's access controls. A sign-in
page in front of one shared DILS instance does not provide isolation
between users. Assess that separately before accepting sensitive uploads
or opening access to a wider group.

### 8. Managing uploaded data and results

Keep `delete_uploaded_fasta_after_completion: false` during installation
and testing. If local policy permits automatic deletion, set it to
`true`. With this setting, refreshing the status can remove the FASTA
copy saved by DILS once Slurm confirms that the analysis finished
successfully and DILS finds the final archive. The YAML, logs and
archive remain available. If Slurm stops reporting the job before DILS
confirms completion, the FASTA copy may remain.

The app offers the archive when it can find it, even if the analysis
status is unknown. Check separately whether Slurm reports that the
analysis succeeded. Results archives contain analysis data and settings.
Apply your site's access and retention rules to the complete run
directory and to downloaded copies.

#### Monitoring analyses

Refresh the analysis status in the web interface. DILS first asks Slurm
accounting through `sacct`. If accounting provides no status, DILS asks
the Slurm controller through `scontrol`. If DILS recorded that an
analysis finished or failed, it can still show that information after
Slurm stops reporting the job. Otherwise, without accounting, DILS may
show the status as unknown.

To investigate a job as the service account, use the job ID shown in
DILS:

```bash
printf 'Slurm job ID: '
read -r dils_job_id
sacct --parsable2 --noheader --jobs "$dils_job_id" --format=JobID,State,ExitCode
scontrol --oneliner show job "$dils_job_id"
```

If Slurm reports completion but DILS cannot find the archive, check the
Slurm logs and confirm that the service account can read the archive in
the analysis's `work/` directory.

### 9. Email notifications

DILS saves notification messages locally but does not send emails. Leave
`notifications_enabled: false` unless your site wants these files. If you
enable them, keep `notification_backend: file`. Users must then supply an
email address, which is recorded in the run settings and used as the
recipient in the generated messages. DILS writes the `.eml` files in
`metadata/notifications/` under the analysis directory. Review their
contents and permissions before enabling this option for users.

### 10. Testing the installation

1. As the service account, run the software checks in the
   [installation guide](installation.md#5-checking-your-installation).
   Confirm that the Slurm commands are available and the compute node
   can read the DILS files and write to the run directory.
2. Open the app and check that **Submit DILS analysis**, **Results viewer**,
   and **Help** are available. Confirm that global run browsing and
   developer tools are hidden. Open the bundled results archive.
3. Before opening the service to users, submit small one- and two-population
   test analyses. For each, record the job ID, compare the status shown by
   DILS with Slurm, inspect the logs, and download and open the archive.
   If accounting is unavailable, check with `scontrol` while Slurm still
   has information about the job.
4. If you enable uploaded FASTA deletion, refresh a successful run after
   its archive appears and verify that only the managed FASTA copy is
   removed. If you enable notifications, verify that the expected local
   `.eml` files are written and that refreshing does not duplicate them.
5. Where a proxy is used, test sign-in, WebSocket connectivity and uploads
   through the site address. Verify that users cannot reach the Streamlit
   port directly and check the storage policy before accepting user data.

### 11. Troubleshooting

| Problem | What to check |
| --- | --- |
| The app cannot start | Check that the server uses the required software versions and starts from the DILS directory. Check whether another service is using port 8501. |
| Settings are ignored | Check that `streamlit/settings.yaml` is readable and valid YAML. Check `DILS_RUNS_ROOT` if the analysis directory is unexpected. |
| Slurm rejects a submission | Read the submission error. Check `sbatch_executable` and the service account's permission to use the chosen Slurm account and partition. |
| The job starts but cannot run DILS | Inspect `logs/slurm/`. Check that the node can find the required software, DILS installation, FASTA, YAML and working directory. |
| The status stays unknown | Check the job with `sacct` and `scontrol` as the service account. Slurm may no longer have information about this analysis. |
| The archive is missing or cannot be downloaded | Check the Slurm logs and the archive path and permissions under `work/`. |
| The uploaded FASTA remains | Check the deletion setting and refresh a run with confirmed Slurm success and an available archive. Check write permission on `input/`. |
| A large upload fails | Check both Streamlit's upload limit and the gateway or proxy's request size and timeout limits. |
