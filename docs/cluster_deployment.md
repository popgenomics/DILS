# Installing DILS on a computing cluster

## 1. Requirements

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

## 2. Installing DILS

As the service account, follow [sections 2–5 of the installation guide](installation.md#2-installing-micromamba)
to download DILS and check the installation. Install the software
versions required by DILS using Micromamba. Install PyPy where Slurm jobs
can run it as `pypy`. Use the same software versions for the web server
and the analyses. After preparing the settings, you can give the service
account read-only access to the DILS directory.

From the DILS directory, copy the example settings once and edit the copy:

```bash
cd "$HOME/DILS-v2026.1"
cp -n streamlit/settings.example.yaml streamlit/settings.yaml
nano streamlit/settings.yaml
```

Set `runs_root`, `local_dev_mode`, the CPU and memory requests, and your
retention policy. The relative paths `bin`, `bin/Snakefile_1pop` and
`bin/Snakefile_2pop` normally stay as supplied. DILS looks for them in its
installation directory. Keep `sbatch_executable: sbatch`,
`sacct_executable: sacct` and `snakemake_executable: snakemake` unless your
site uses a different command or script. The [settings template](../streamlit/settings.example.yaml)
lists all options.

<a name="8-slurm-submission-behavior"></a>

## 3. Connecting DILS to Slurm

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

## 4. Configuring CPU and memory resources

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

## 5. Choosing where analyses are stored

Set `runs_root` to an absolute path outside the repository. Create that
directory with permissions that let the service account and its Slurm
jobs read and write there. Restrict other users' access to the data. Use
paths without spaces or special characters.

```yaml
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

## 6. Starting the web server

Start Streamlit from the DILS directory under the service account. If the
reverse proxy runs on the same host, use `127.0.0.1` to restrict direct
access to Streamlit to the server itself.

```bash
cd "$HOME/DILS-v2026.1"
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

## 7. User authentication and security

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

## 8. Managing uploaded data and results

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

### Monitoring analyses

Refresh the analysis status in the web interface. DILS first asks Slurm
accounting through `sacct`. If accounting provides no status, DILS asks
the Slurm controller through `scontrol`. If DILS recorded that an
analysis finished or failed, it can still show that information after
Slurm stops reporting the job. Otherwise, without accounting, DILS may
show the status as unknown.

To investigate a job as the service account, use the job ID shown in
DILS:

```bash
read -r -p "Slurm job ID: " dils_job_id
sacct --parsable2 --noheader --jobs "$dils_job_id" --format=JobID,State,ExitCode
scontrol --oneliner show job "$dils_job_id"
```

If Slurm reports completion but DILS cannot find the archive, check the
Slurm logs and confirm that the service account can read the archive in
the analysis's `work/` directory.

## 9. Email notifications

DILS saves notification messages locally but does not send emails. Leave
`notifications_enabled: false` unless your site wants these files. If you
enable them, keep `notification_backend: file`. Users must then supply an
email address, which is recorded in the run settings and used as the
recipient in the generated messages. DILS writes the `.eml` files in
`metadata/notifications/` under the analysis directory. Review their
contents and permissions before enabling this option for users.

## 10. Testing the installation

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

## 11. Troubleshooting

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
