# Installing DILS on a computing cluster

## 1. Requirements

Set up DILS on a host that can run Streamlit and submit jobs to an existing
Slurm installation. Use a dedicated service account with permission to
submit and inspect its own jobs. DILS sends one batch job per analysis.
Snakemake runs all analysis steps inside that Slurm allocation.

Both the web server and the compute node need access to the DILS files
and the analysis directory at the same paths. The compute node also needs
the DILS software environment, PyPy and the two supplied executables.
Provide the Slurm commands `sbatch`, `sacct` and `scontrol` on the web
server. The release was tested on Linux x86-64 in single-node allocations.
Public deployment, authentication, user isolation and multinode operation
were outside that validation. [Installation guide](installation.md) ·
[Streamlit submission validation](development/STREAMLIT_SLURM_VALIDATION.md)

## 2. Installing DILS

As the service account, follow [sections 2–5 of the installation guide](installation.md#2-installing-micromamba)
to download the release, create the locked Micromamba environment and check
the software. Install PyPy where the Slurm jobs can run it as `pypy`.
Use the same locked package set for the server and the jobs. You can make
the repository read-only to the service after preparing its settings.

From the DILS directory, copy the example settings once and edit the copy:

```bash
cd "$HOME/DILS-v2026.1"
cp -n streamlit/settings.example.yaml streamlit/settings.yaml
nano streamlit/settings.yaml
```

Set `runs_root`, `local_dev_mode`, the CPU and memory requests, and your
retention policy. The relative paths `bin`, `bin/Snakefile_1pop` and
`bin/Snakefile_2pop` normally stay as supplied. DILS resolves them from the
repository. Keep `sbatch_executable: sbatch`, `sacct_executable: sacct` and
`snakemake_executable: snakemake` unless the deployment needs a different
executable or a launcher script. The [settings template](../streamlit/settings.example.yaml)
lists all options.

<a name="8-slurm-submission-behavior"></a>

## 3. Connecting DILS to Slurm

Streamlit calls `sbatch` from the analysis's `work/` directory and submits
the Snakemake command with `--wrap`. Standard output and standard error go
to `logs/slurm/` outside the workflow's result directory, where they remain
available after archive creation. The service account needs permission to
submit jobs to the chosen account and partition.

If site policy requires explicit account or partition options, put those
options in a site-local launcher. For example, save this script outside
the repository, replace the uppercase values with your site's names, and
make it executable with `chmod +x`:

```bash
#!/usr/bin/env bash
exec sbatch --account=PROJECT_ACCOUNT --partition=PARTITION "$@"
```

Set `sbatch_executable` to the absolute path of that script. Keep the
arguments supplied by DILS, including its request for one task, the CPU
and memory requests, and the log paths.

If the Slurm job does not inherit the server's environment, use a
site-local launcher for `snakemake_executable`. For an installation using
the paths in the installation guide, a launcher can contain:

```bash
#!/usr/bin/env bash
export PATH="$HOME/.local/bin:$PATH"
exec "$HOME/.local/bin/micromamba" -r "$HOME/.local/share/dils-micromamba" \
  run -n dils snakemake "$@"
```

Make it executable, set `snakemake_executable` to its absolute path and
adapt the paths if your software lives elsewhere. Confirm that the node
can run `pypy`, `Rscript`, and the executables in `bin/`. Where shared
filesystems take longer than five seconds to show new outputs, you can
add Snakemake's `--latency-wait SECONDS` option in this launcher. Verify
path and file visibility on your own cluster.

## 4. Configuring CPU and memory resources

Edit these keys in `streamlit/settings.yaml`:

```yaml
default_cpus: 2
default_memory_gb: 8
```

This example requests two CPUs per task and `--mem=8G` for the whole
allocation. DILS passes the CPU count to Snakemake. Users do not set these
values in the web interface, which uses light mode. Allow at least two
CPUs to match the workflows' light-mode R worker count. Choose memory and
time limits for your datasets and cluster policy. The example allocation
was used for a small one-population validation and is not a general
resource estimate.

## 5. Choosing where analyses are stored

Set `runs_root` to an absolute path outside the repository. Create that
directory with permissions that let the service account and its Slurm
jobs read and write there. Restrict other users' access to the data. Use
paths without spaces or shell metacharacters.

```yaml
runs_root: /path/to/shared/dils_runs
local_dev_mode: false
delete_uploaded_fasta_after_completion: false
notifications_enabled: false
```

Replace the example path with a site directory visible to both the server
and the compute node. The environment variable `DILS_RUNS_ROOT` overrides
only `runs_root`. Check it if analyses appear in an unexpected location.

For each analysis, `input/` holds the FASTA copy, `config/` holds its YAML,
`logs/slurm/` holds the Slurm logs, and `work/` contains the final
`<run_id>.tar.gz` archive. Allow space for uploads, intermediate files,
archives and logs from concurrent analyses. Set quotas and retention
according to local policy.

## 6. Starting the web server

Start Streamlit from the DILS directory under the service account. If the
reverse proxy runs on the same host, bind Streamlit to loopback:

```bash
cd "$HOME/DILS-v2026.1"
micromamba run -n dils streamlit run streamlit/app.py \
  --server.address=127.0.0.1 --server.port=8501
```

Open the configured site address in your browser. For local testing, the
address is `http://127.0.0.1:8501`. Press **Ctrl+C** to stop a server started
in the foreground. For a permanent service, use your site's service
manager and specify the repository as its working directory. Make the
Micromamba and PyPy paths available there, since a service may start
without loading an interactive shell configuration.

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
`true`. With this setting, a status refresh can remove the app-managed
FASTA copy once Slurm success and a final archive are confirmed. It
leaves the YAML, logs and archive available. A scheduler record that
expires before success is confirmed can prevent automatic deletion.

The app offers the archive when it can find it, even if the scheduler
state is unknown. An available archive and a successful Slurm exit are
separate checks. Results archives contain analysis data and settings.
Apply your site's access and retention rules to the complete run
directory and to downloaded copies.

### Monitoring analyses

Refresh the analysis status in the web interface. DILS first asks Slurm
accounting through `sacct`. If it cannot obtain a state, DILS asks the
controller through `scontrol`. A previously recorded terminal state can
still be shown after the job record expires. Without accounting, jobs
whose controller records have expired may remain unknown.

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
   If accounting is unavailable, check the controller before its record
   expires.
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
| The app cannot start | Verify the locked environment and the server's working directory. Check for an existing service on port 8501. |
| Settings are ignored | Check that `streamlit/settings.yaml` is readable and valid YAML. Check `DILS_RUNS_ROOT` if the analysis directory is unexpected. |
| Slurm rejects a submission | Read the submission error. Check `sbatch_executable` and the service account's permission to use the chosen Slurm account and partition. |
| The job starts but cannot run DILS | Inspect `logs/slurm/`. Check software paths and verify that the node sees the repository, FASTA, YAML and working directory at the expected paths. |
| The status stays unknown | Check the job with `sacct` and `scontrol` as the service account. The job may have aged out of the controller's records. |
| The archive is missing or cannot be downloaded | Check the Slurm logs and the archive path and permissions under `work/`. |
| The uploaded FASTA remains | Check the deletion setting and refresh a run with confirmed Slurm success and an available archive. Check write permission on `input/`. |
| A large upload fails | Check both Streamlit's upload limit and the gateway or proxy's request size and timeout limits. |
