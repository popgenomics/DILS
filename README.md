# DILS

**Demographic Inferences with Linked Selection** (DILS) uses Approximate
Bayesian Computation (ABC) to compare demographic and genomic models, estimate
parameters, and assess goodness of fit from multilocus DNA sequence alignments.
It supports one- and two-population analyses.

## Get started

Create the locked Linux x86-64 environment from the repository root. Provide
`pypy` on PATH before running an analysis. The lock includes Python, R, the
scientific libraries, Snakemake, and Streamlit. The workflows also use the C
executables shipped with the repository. See the installation guide for native
build commands and runtime checks.

```bash
micromamba create -n dils -f envs/dils-linux-64.explicit.txt
```

- **Command line.** Run `bin/Snakefile_1pop` or `bin/Snakefile_2pop` with a
  run YAML and an external working directory. Start with a dry run.
  [CLI instructions](docs/installation.md#run-snakemake-from-the-command-line)
  · [Running on a computing cluster](docs/cluster_deployment.md#part-i-command-line)
  · [One-population YAML](bin/example_config_1pop.yaml)
  · [Two-population YAML](bin/example_config_2pop.yaml)
- **Streamlit.** Start the app from the locked environment. It prepares the run
  files and submits Snakemake through an existing Slurm installation. The
  Results viewer also opens archives without Slurm.
  [Local startup](docs/installation.md#start-streamlit-locally)
  · [Deploying a shared web service](docs/cluster_deployment.md#part-ii-web-interface)
  · [Settings example](streamlit/settings.example.yaml)

## Documentation

- [Installation and automated regression tests](docs/installation.md)
- [User manual and scientific references](docs/user_manual.md)
- [Summary statistics and inference stages](docs/development/SUMMARY_STATISTICS_AUDIT.md)
- [Maintenance release notes and compatibility](RELEASE_NOTES.md)
- [Final integration validation](docs/development/FINAL_VALIDATION.md)

The [Darling/Lighthouse example](example/DarlingLighthouseSFS.yaml) accompanies
the bundled Mytilus FASTA archive. Extract the FASTA before running DILS. The
bundled [historical results archive](example/byWQxjtdnp.tar.gz) can be opened
directly in the Streamlit viewer. [Example instructions](example/tuto.txt)

The R/Shiny interface, cluster-era launchers and other historical code remain
in the repository for reference. The original PDF is available in the
upstream Git tree at `42c3cf9:manual.pdf`. Use the guides above for current
installation and execution.

## Citation and support

The scientific background and references are in the [user manual](docs/user_manual.md#19-references).
For questions about installation, use or interpretation, see the
[DILS discussion group](https://groups.google.com/forum/#!forum/dils---demographic-inferences-with-linked-selection).
