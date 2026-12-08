#!/usr/bin/bash
## Historical launcher. See docs/installation.md for the supported CLI.
## launch DILS for 1 populations
## the provided argument is for --configfile, expecting the yaml file
module load pypy/2.7-5.10.0
module load snakemake
module load r/3.6.3
module load python/2.7
binpath="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
snakemake --snakefile "${binpath}"/Snakefile_1pop -p -j 140 --configfile "${1}" --cluster-config "${binpath}"/cluster_1pop.json --cluster "sbatch --nodes={cluster.node} --ntasks={cluster.n} --cpus-per-task={cluster.cpusPerTask} --time={cluster.time} --mem-per-cpu={cluster.memPerCpu}" --latency-wait 10 --quiet


