# D3 · Local Streamlit and Slurm validation

The validation used the locked DILS environment and the same 24-locus
Darling FASTA and one-population light-mode scientific settings as D2.
Streamlit ran on `127.0.0.1:8501`. The app was set to request two CPUs
and 8 GiB on the host's shared partition, with uploaded FASTA retention
enabled. Run files were directed to scratch outside the source checkout.

## Browser submission

The browser accepted the FASTA upload and displayed the configuration
preview. The saved YAML matched all D2 scientific values, including the
mutation rate, filtering thresholds and priors. The saved FASTA was
byte-identical to the input. The app submitted one batch job and displayed
the scheduler's job ID. Its saved command and Slurm's submit record
agreed on one task, two CPUs per task, 8 GiB of RAM and the
`Snakefile_1pop` workflow with `-j 2`. Slurm confirmed the requested
allocation and the external working directory. The running Snakemake
process used the locked environment's Python and inherited its
`CONDA_PREFIX` and leading `PATH` entry.

## D3a · Slurm status

In the browser's Existing runs view, refreshing the submitted run
displayed the disabled-accounting error. The app retained the
`submitted` status, job ID and log paths. Because refresh exits before
checking the expected archive, the Results viewer's direct upload is
the available route once the job produces the archive. The controller
still reported `RUNNING` at closeout. Archive creation and browser
loading remain unverified for this run.

The app queries ordinary `sacct` for job state and exit code. The host
has accounting storage disabled. A query for the completed D2 job returned
`Slurm accounting storage is disabled`, and the controller had aged out
that job. The D2 validation had captured its final state before expiry.

Slurm's standard `jobcomp/filetxt` plugin is enabled. Its writer records
job state and exit code, and Slurm provides a completion-only query via
`sacct --completion`. On this host the completion directory is private
to the Slurm service account, so the query returned a permission error
as the Streamlit user. At D3a, the app called ordinary `sacct`. Access
to the file would help a caller using the completion query after a
job ends. The controller can supply live and recently finished job
details through `squeue` and `scontrol show job`. Durable app monitoring
through ordinary `sacct` requires accessible Slurm accounting.

[Slurm sacct manual](https://slurm.schedmd.com/sacct.html) ·
[Slurm configuration reference](https://slurm.schedmd.com/slurm.conf.html) ·
[D2 validation](END_TO_END_VALIDATION.md)

## D3b · Job 59 completion

Before the controller expired the record, `scontrol show job` reported
`COMPLETED` with exit code `0:0`. The Snakemake log recorded 259 of 259
steps. The gzip integrity check and tar listing passed, and Chromium
opened the 26-entry archive in the Streamlit Results viewer. The saved
FASTA was still present and byte-identical to the D2 input.

## D3b · Monitoring behavior

Refresh now tries ordinary `sacct` first, then
`scontrol --oneliner show job <id>` if accounting errors, times out or
returns no top-level state. Pending and running statuses are distinct.
For successful completion, refresh requires a scheduler response of
`COMPLETED` with exit code `0:0`. Failures and cancellations retain
their scheduler state and exit code when available. Archive discovery
and download are independent of job status.

The controller can only report jobs whose records it still retains.
After job 59 aged out, the updated browser view displayed `unknown`
and offered the archive download. The earlier completed state had been
captured separately, before the app refresh. If a refresh has already
recorded a terminal state in the run metadata, subsequent failed
queries preserve it. [Slurm scontrol manual](https://slurm.schedmd.com/scontrol.html) ·
[Slurm controller retention settings](https://slurm.schedmd.com/slurm.conf.html#OPT_MinJobAge)


A separate one-CPU Slurm smoke job exited with code 7. With accounting
disabled, the app's controller fallback recorded `FAILED` and `7:0`.
The locked environment passed all 13 automated tests, including six
focused monitoring regressions.
