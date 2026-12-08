# Reproducible native installation

The shared Micromamba environment includes Python, R, Streamlit and the local Snakemake executor. Both entry points use the same scientific dependencies.

## Create the environment

From the DILS checkout, recreate the tested Linux x86-64 package set using the explicit lock. It records exact builds and checksums from conda-forge and Bioconda.

```bash
micromamba create -n dils -f envs/dils-linux-64.explicit.txt
```

To resolve a fresh environment from the direct requirements, use strict channel priority. The selected builds may differ from the lock.

```bash
micromamba create -n dils --strict-channel-priority -f environment.yml
```

- Provide `pypy` on PATH for FASTA preprocessing and summary statistics. The checked runtime was PyPy 8.1.1 with Python 3.12.15.
- The workflows use the bundled Linux x86-64 executables `bin/msnsam` and `bin/RNAseqFGT` and host shell utilities, including Bash, `awk`, `grep`, `sort`, `tail`, `tar` and gzip. The bundled executables require a compatible glibc.
- Streamlit job submission uses host `sbatch`. Status tracking queries `sacct` first and falls back to `scontrol` on PATH when accounting cannot provide a job state. Local CLI execution uses Snakemake directly.

## Start Streamlit locally

Copy `streamlit/settings.example.yaml` to `streamlit/settings.yaml`. Set `runs_root` to a writable directory outside the checkout and keep `delete_uploaded_fasta_after_completion: false` to retain uploaded input. Set CPU and memory requests to fit the site's Slurm allocation policy. [App settings template](../streamlit/settings.example.yaml) · [Slurm configuration](cluster_deployment.md)

```bash
micromamba run -n dils streamlit run streamlit/app.py \
  --server.address=127.0.0.1 --server.port=8501
```

Without readable Slurm accounting, refresh can show live or recently finished jobs while the controller retains their records. Refresh preserves any observed terminal status in the run metadata. A job whose record has expired shows as `unknown` if no terminal status was saved. Archive availability is checked independently. Use the run's **Download results archive** button when available, then open the archive in the Results viewer. [Slurm scontrol manual](https://slurm.schedmd.com/scontrol.html) · [D3 validation](development/STREAMLIT_SLURM_VALIDATION.md)

The tracked historical archive `example/byWQxjtdnp.tar.gz` can be loaded via **Upload .tar.gz** in the Results viewer. [User manual](user_manual.md)

## Run Snakemake from the command line

Activate the same environment in a shell with the Micromamba hook loaded.

```bash
micromamba activate dils
python --version
Rscript --version
snakemake --version
```

Use the one- or two-population Snakefile and a run YAML, with the working directory outside the checkout. For a graph-only check, use `--dry-run`.

```bash
micromamba run -n dils snakemake --snakefile "$PWD/bin/Snakefile_1pop" \
  --directory /path/to/work --cores 2 --dry-run --configfile /path/to/run.yaml
```

Use absolute paths in the run YAML for `infile` and `config_yaml`. Dependency and viewer checks establish installation readiness. Scientific validation requires separate regression runs.

[Direct requirements](../environment.yml) · [Linux x86-64 lock](../envs/dils-linux-64.explicit.txt)
