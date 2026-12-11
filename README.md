# DILS

**Demographic Inferences with Linked Selection** (DILS) uses Approximate
Bayesian Computation (ABC) to compare demographic and genomic models, estimate
parameters, and assess goodness of fit from multilocus DNA sequence alignments.
It supports one- and two-population analyses.

## Get started

Open a terminal and run:

```bash
git clone https://github.com/popgenomics/DILS.git
cd DILS
bash install.sh
./dils web
```

The web interface starts in user mode. Start it with `./dils web --dev` to
show developer tools. Restart without `--dev` to return to user mode. For
local analyses, `./dils web --cores 8` sets the total CPU budget for each
analysis in that session. Command-line and local web analyses default to two
CPUs. Use one or more CPUs, up to the number available. Light mode reduces the
scientific workload independently of the CPU budget. Simulations can run at
the same time, and random forests can use multiple CPUs. Large reference
tables can require substantial RAM. For Slurm web deployments, the administrator
sets the resources.

To run an analysis from a YAML file instead:

```bash
./dils my_analysis.yaml
./dils my_analysis.yaml --cores 8
```

Slurm is optional. The DILS installer never installs it.
[Ubuntu prerequisites and installation](docs/installation.md)
· [Command-line instructions](docs/installation.md#run-snakemake-from-the-command-line)
· [One-population YAML](bin/example_config_1pop.yaml)
· [Two-population YAML](bin/example_config_2pop.yaml)
· [Local web interface](docs/installation.md#start-streamlit-locally)
· [Running on a computing cluster](docs/cluster_deployment.md#part-i-command-line)
· [Deploying a shared web service](docs/cluster_deployment.md#part-ii-web-interface)
· [Settings example](streamlit/settings.example.yaml)

## Command-line examples

| Command                                  | Description                                             |
| ---------------------------------------- | ------------------------------------------------------- |
| `bash install.sh`                        | Install DILS and its dependencies                       |
| `./dils --help`                           | Display help and analysis settings                      |
| `./dils --version`                        | Display the version and release date                    |
| `./dils web`                             | Open the web interface in user mode                     |
| `./dils web --cores 8`                   | Allow up to 8 CPUs for local web analyses               |
| `./dils web --dev`                       | Open the web interface in developer mode               |
| `./dils web --port 8502`                 | Use a different web port                               |
| `./dils web --dev --cores 8 --port 8502`  | Combine web options                                    |
| `./dils my_analysis.yaml`                | Run an analysis from a YAML file                       |
| `./dils my_analysis.yaml --cores 8`      | Run an analysis using up to 8 CPUs                     |
| `./dils my_analysis.yaml --dry-run`      | Check the analysis settings without running simulations |

### Running analyses in the background

Once a local web analysis has started, you can refresh the page, close your
browser or stop the DILS web interface without interrupting the analysis.

Restart DILS and select **Existing runs** to check progress and download your
results. The analysis status is updated automatically while the status page
is open.

Keep your computer running. Suspending it pauses the calculations, while
shutting it down or restarting it interrupts the analysis.

## Documentation

- [Installation and automated regression tests](docs/installation.md)
- [User manual and scientific references](docs/user_manual.md)
- [Summary statistics and inference stages](docs/development/SUMMARY_STATISTICS_AUDIT.md)
- [DILS v2026.3 release notes](docs/releases/v2026.3.md)
- [DILS v2026.2.2 release notes](docs/releases/v2026.2.2.md)
- [DILS v2026.2.1 release notes](docs/releases/v2026.2.1.md)
- [DILS v2026.2 release notes](docs/releases/v2026.2.md)
- [DILS v2026.1 release notes and compatibility](RELEASE_NOTES.md)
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
[DILS discussion group](https://groups.google.com/g/dils---demographic-inferences-with-linked-selection).
