# DILS D2 command-line validation

D2 used the locked Linux x86-64 `dils` environment and the bundled `msnsam` and RNAseqFGT executables. The initial local checks and the complete one-population run were limited to two CPUs. The two-population workflow was resumed inside an eight-CPU, 24 GiB Slurm allocation. The small datasets support execution and consistency checks. Model recovery and estimation accuracy require separate experimental validation.

## Datasets

Both subsets came from the archived Mytilus FASTA. Records were streamed in archive order and grouped by locus. One analysis selected Darling. The other selected Darling as A and Lighthouse as B. The selector kept the first 24 loci per analysis that satisfied the existing sequence and coding-length filters. It used the current codon table, uppercase-`N` sequence filter, terminal trimming and synonymous length calculation. It used those criteria before observing any simulation or inference result. Original sequence bytes, FASTA headers and record order were preserved. The complete FASTA was never extracted. [Mytilus archive](../../example/mytilus_renamed.tar.xz)

| Analysis | Archive loci inspected | Rejected by counts / usable length | Retained | Sequences per locus | Raw length range |
| --- | ---: | --- | ---: | --- | --- |
| Darling | 201 | 170 / 7 | 24 | 6 | 675–4722 bp |
| Darling and Lighthouse | 227 | 196 / 7 | 24 | 6 per population | 672–3747 bp |

Both runs used coding mode, no outgroup, `max_N_tolerated: 0.2`, `Lmin: 100`, `nMin: 6`, `mu: 2.763e-8`, `rho_over_theta: 0.5` and light mode. The one-population priors follow the README example. The two-population run retains the example's constant-size, bimodal-barrier settings and `useSFS: 1`. The active preprocessing rules retained all 24 selected loci in each run, and the observed and recombination targets succeeded. [Example run configuration](../../example/DarlingLighthouseSFS.yaml) · [D1b observed-data checks](OBSERVED_DATA_VALIDATION.md)

| Output | One-population rows × named columns | Two-population rows × named columns |
| --- | --- | --- |
| `ABCstat_global.txt` | 1 × 9 | 1 × 48 |
| `ABCstat_loci.txt` | 24 × 5 | 24 × 24 |
| `ABCjsfs.txt` | 1 × 6 | 1 × 49 |

Retained Darling locus IDs in source order:

```text
Contig11729__m_8453 Contig12413__m_8908 Contig132__m_86 Contig14160__m_10309
Contig15583__m_11555 Contig15694__m_11665 Contig16354__m_12269 Contig16762__m_12652
Contig16807__m_12689 Contig17140__m_12984 Contig17355__m_13193 Contig17494__m_13318
Contig1829__m_1261 Contig18323__m_14042 Contig18682__m_14361 Contig18748__m_14419
Contig19074__m_14733 Contig19268__m_14915 Contig19334__m_14971 Contig19420__m_15061
Contig19663__m_15260 Contig20298__m_15821 Contig20415__m_15939 Contig20508__m_16024
```

Retained Darling/Lighthouse locus IDs in source order:

```text
Contig132__m_86 Contig14160__m_10309 Contig15694__m_11665 Contig16807__m_12689
Contig17140__m_12984 Contig17494__m_13318 Contig1829__m_1261 Contig18323__m_14042
Contig18682__m_14361 Contig18748__m_14419 Contig19074__m_14733 Contig19268__m_14915
Contig19334__m_14971 Contig19420__m_15061 Contig19663__m_15260 Contig20298__m_15821
Contig20415__m_15939 Contig20508__m_16024 Contig20554__m_16063 Contig20667__m_16191
Contig21005__m_16504 Contig21053__m_16546 Contig21328__m_16769 Contig21445__m_16876
```

## Light-mode workload and execution budget

Model lists, batch sizes and counts, iteration numbers, forest sizes and posterior sizes are set in the active code. The run YAML selects light or standard mode, the populations and observed filtering, the priors, and two-population options such as growth and SFS. It has no finer simulation-budget controls. [One-population DAG](../../bin/Snakefile_1pop) · [Two-population DAG](../../bin/Snakefile_2pop)

| Stage | One population | Two populations |
| --- | --- | --- |
| Prior model comparison | 6 models × 10 batches × 1000 replicates, 10,000 per model | 14 models × 5 batches × 1000 replicates, 5,000 per model |
| Classification | 250 trees per forest, two R workers | 250 trees per forest, two R workers |
| Parameter estimation and refinement | Seven rounds, 25 batches × 1000 per round. Posterior requests 1000/500/1000/500/1000/500/1000 | Five rounds, batches 20/10/20/10/20 × 1000. Posterior requests 250/250/1000/250/1000 |
| RF regression | First 5,000 reference rows, 1000 trees per parameter | First 10,000 reference rows, 1000 trees per parameter |
| Posterior predictive GOF | Two rounds, each 5 batches × 1000 | Two rounds, each 10 batches × 1000 |
| Locus-specific comparison | Absent from DAG | DAG includes one batch with an argument of 10,000 per migration/isolation branch when applicable |

The fixed RF regression slices require at least 5,000 and 10,000 valid rows respectively. ABC-RF classification needs populated classes and usable finite predictors. Its default LDA augmentation depends on nonzero within-class variation and adequate rank. The neural-net stage uses the posterior request as a distance quantile over the reference rows and needs valid distances, weights and parameter ranges for transformations. The code supplies no general smaller valid training size. [One-population estimator](../../bin/get_parameters_1pop.R) · [Two-population estimator](../../bin/get_parameters_2pop.R)

The one-population default requests 245,000 multilocus simulations across prior comparison, seven estimation rounds and two GOF rounds. The two-population default requests 170,000 across those stages, with additional conditional locus-specific work. Its 80 posterior batches and 20 GOF batches each include a fixed 30-second wait. At two cores those waits alone cost at least 25 minutes. The initial two-population execution therefore stopped after model comparison. After the budget was relaxed, the remaining jobs resumed with eight logical CPUs and 24 GiB in one Slurm allocation. The resume dry run excluded observed preprocessing, recombination, all 70 completed reference batches and model comparison.

| Two-population rule or rule group | Light-mode waits | Aggregate wait time |
| --- | ---: | ---: |
| `fasta2ABC_2pops` | 1 | 30 s |
| `simulation_best_model` through `simulation_best_model_5` | 20 + 10 + 20 + 10 + 20 | 40 min |
| `simulation_gof` and `simulation_gof_2` | 10 + 10 | 10 min |
| `simulation_locus_modelComp` | 1 | 30 s |
| `PCA_SS` | 1 | 30 s |
| `targets` | 1 | 30 s |

These are 52 minutes of aggregate wait time, with 51.5 minutes in the resumed portion. Overlap makes the elapsed overhead dependent on scheduling and the critical path. At eight CPUs the wait-only critical path is at least nine minutes from a fresh run and eight and a half minutes from the saved model comparison. The first Git revision already contains posterior batch waits. Commit `7755407` added waits next to historical notification code. The older shared-filesystem launcher set `--latency-wait 10` in commit `a55a7b7`. Cluster file visibility and submission or notification timing are plausible motivations. The history does not document the purpose of each wait. [PERF-001](BUG_REGISTRY.md#perf-001--fixed-30-second-waits-in-the-active-workflows)

## Simulation and reference data checks

The active pilot targets were `Constant_1N` and `Expansion_2N` for one population, and `SI_1N` and `SC_2M_2N` for two. Each requested 24,000 locus simulations and produced 1,000 prior rows, 1,000 summary-statistic rows and 1,000 SFS rows. The reported dataset indices ran from 0 to 999 in batch order. Simulated summary-statistic and SFS headers matched the corresponding observed headers.

Fresh captured replays of the ordinary `Constant_1N` and `SI_1N` pipelines each emitted exactly 24,000 native ms-format blocks. For every block, the echoed parameter line matched the input to msnsam, the locus length and sample sizes matched the corresponding `bpfile` position, and polymorphic blocks contained the expected number of haplotypes. A zero-site block has no haplotype strings. The per-locus parameter values matched the corresponding prior row and the block groups matched the per-replicate statistic and SFS counts. These captures used fresh prior draws.

For a small hand-built ms-format dataset per population configuration, observed and simulated calculators returned the same ordered predictors and folded spectra after accounting for the dataset label. This checks compatibility for the exercised inputs. [Simulation-stage tests](../../tests/test_simulation_stage.py)

The stock Python prior generators use both NumPy and Python random functions. A caller can set their generators separately via `numpy.random.seed` and `random.seed`, and R provides `set.seed`. The active entry points expose none of these through the run YAML. msnsam supports `-seeds` and a per-directory `seedms` file. Both fresh captures started at the bundled default `3579 27011 59243`. Exact inference results are therefore observations from this run. The regression checks use dimensions, counts and deterministic hand inputs. [One-population prior generator](../../bin/priorgen_1pop.py) · [Simulator seed implementation](../../msnsam/rand1.c)

## One-population execution and archive

The full workflow passed. The staged inference command first omitted `targets`. The resulting work tree was copied before running the unmodified default target, which archived 26 files and removed the active result tree. The first inference pass through PCA took 254.93 s, with 430.89 user-CPU seconds, 16.02 system-CPU seconds and a peak process RSS of approximately 1.01 GiB. Final archive creation took 1.67 s. Preprocessing and the first two batches took 1.70 s and 1.47 s per batch respectively.

All six models had 10,000 rows. The classifier used the eight global summary predictors and folded bins `fA1`, `fA2` and `fA3` after variance filtering, before LDA augmentation. The hierarchical path was Expansion (reported probability 0.617733), then heterogeneous effective size (0.991667), yielding `Expansion_2N`. The class errors for Constant, Contraction and Expansion at the first split were 0.35005, 0.11210 and 0.34965. For heterogeneous and homogeneous effective size they were 0.19910 and 0.13980. Both LDA fits warned about collinear variables.

All seven parameter rounds produced their requested posterior row counts and 10,000-row prior exports. The five parameters were `N`, `Npast`, `shape_N_a`, `shape_N_b` and `Tdem`. Neural-net estimation used logit transformation with bounds from each round's reference data. In round 7 the neural-net medians were approximately 406,059, 226,648, 2.712, 3.446 and 390,428 respectively. All inspected quantiles and RF summaries were finite. The report's `HPD` heading denotes numerical 2.5% and 97.5% quantiles, and its RF midpoint is the RF expectation. The final round's neural-net `N` reached approximately 580,643, above the initial prior ceiling of 500,000. The effect of resampling across rounds and the intended role of the original bounds deserve a separate check. The plot code warned that its ggplot2 line-size aesthetic is deprecated.

Each GOF stage completed 5,000 posterior predictive replicates and produced eight statistic rows and a three-bin SFS table. Observed values matched the observed statistics, and independent pooling of all five batches reproduced the reported predictive means and SFS medians. FDR-adjusted values were finite and ranged from 0.1312 to 0.4842 in the first round and 0.2208 to 0.4696 in the final round. The expansion ordering `Npast <= N` held in all 25,000 initial estimation draws. The adjusted posteriors contained reversals in 28 of 1,000 initial rows and seven of 1,000 final rows. The predictive runs included 122 and 37 reversed-size draws respectively. The PCA input and coordinates each contained 6,001 rows, including 2,000 draws each from the prior, first posterior and final posterior and the single observed dataset. The first three components accounted for 90.31% of variance. [Joint-support issue](BUG_REGISTRY.md#bug-015--posterior-adjustment-can-violate-joint-model-constraints)

The gzip archive passed its integrity check. Every archive member agreed byte for byte with the preserved copy, including the SFS plot, observed statistics, parameter reports and PCA outputs. The Streamlit archive loader and Results parser opened it and read the 24 loci, both 1,000-row posterior tables, both GOF tables, and 6,001 PCA coordinates.

## Two-population model comparison

The local model-comparison target completed in 128.82 s with about 1.31 GiB peak process RSS. All 14 candidate models supplied 5,000 rows each. The first classifier's logged input contained 53 predictors before LDA, including 27 SFS bins. Reconstructing the variance-filter selection from the saved reference data gave the same 53 columns and the same count in the executed later subsets.

| Comparison | Selected class | Reported probability | Class errors |
| --- | --- | ---: | --- |
| Migration or isolation | Isolation | 0.91280 | Isolation 0.10060, migration 0.03525 |
| Ancient migration or strict isolation | AM | 0.69247 | AM 0.08890, SI 0.74360 |
| Homogeneous or heterogeneous effective size | Heterogeneous | 0.72307 | Heterogeneous 0.25187, homogeneous 0.13453 |
| Four AM models | `AM_1M_2N` | 0.42847 | AM_1M_1N 0.56020, AM_1M_2N 0.52600, AM_2M_1N 0.53500, AM_2M_2N 0.54700 |

The initial isolation label includes models with ancient migration. It denotes the absence of ongoing migration within this hierarchy. All four LDA fits warned of collinearity. The high SI and within-AM classification errors show why the selected model is a functional result for this fixture.

## Completed two-population workflow

The resumed Slurm job completed all 110 remaining inference jobs, copied the result tree, and then executed the single stock default archive rule. Job elapsed time was 26 min 36 s. Inference took 1563.31 s and the archive rule took 30.90 s, including its 30-second wait. Slurm allocated 8 logical CPUs and 24 GiB. The job cgroup recorded 2238.08 CPU seconds and a 1.81 GiB memory peak. GNU time reported a peak process RSS of approximately 1.67 GiB during inference.

The first, third and fifth estimation rounds each used 20,000 simulated reference rows. The second and fourth used 10,000. All five exported 10,000 prior rows and returned 250, 250, 1000, 250 and 1000 adjusted posterior rows, respectively. All nine parameters had finite posterior values and the RF summaries were readable. Posterior tables store coalescent-scale values for population sizes and times. The text reports scale sizes by `Nref = 250000` and times by `4 × Nref`. The neural-net estimator normally applies logit transforms, with alternatives for nonpositive values and sparse discrete supports. The final adjusted posterior medians and 2.5–97.5% quantiles on the text report's scale were:

| Parameter | Median | 2.5–97.5% quantiles |
| --- | ---: | --- |
| N1 | 247,190 | 216,949–280,423 |
| N2 | 359,623 | 328,221–391,612 |
| Na | 489,295 | 373,643–619,747 |
| shape_N_a | 3.375 | 2.929–3.842 |
| shape_N_b | 2.138 | 1.933–2.333 |
| Tsplit | 955,142 | 843,138–1,079,792 |
| Tam | 722,479 | 675,502–768,711 |
| M12 | 20.447 | 18.471–22.516 |
| M21 | 17.388 | 15.395–19.424 |

The first adjusted posterior had 33 of 250 rows with `Tam > Tsplit`. The first joint predictive run had 1,336 draws at the clipped boundary `Tam = Tsplit`. The final posterior and final predictive parameters had zero reversed or tied event times. The locus-specific rules also completed. With this AM model, the native launcher produced the expected empty migration and isolation batch placeholders, and the R rule assigned all 24 loci the workflow's isolation label. Those assignments are the default branch outcome. The heterogeneous-migration monolocus simulation path remains untested. [Joint-support and monolocus issues](BUG_REGISTRY.md)

Each GOF stage completed 10,000 predictive replicates and produced 39 summary-statistic rows and a 4 × 49 SFS table. Pooling the preserved batches reproduced the predictive means and SFS medians. The observed summary values and SFS counts matched both tables. In the final GOF, the fraction of loci with both shared polymorphism and fixed differences was 0.66667 observed versus 0.26475 predicted, with an FDR-adjusted value of zero at the reported precision. This is a material fit discrepancy for this input. The first three PCA components explained 56.80% of the 6,001-row plot distribution's variance.

All 25 archive members matched the preserved result tree byte for byte and passed gzip integrity validation. The Results parser loaded the archive, including the 24 loci, both posteriors, both GOF tables, the RF summary, 24 locus-specific rows and 6,001 PCA coordinates. The stock two-population archive omits the generated SFS and posterior PDFs. Those PDFs are in the preserved tree.

The complete runs yielded 245,000 and 170,000 multilocus simulations across the ordinary one- and two-population simulation stages. For all checked batches, prior, statistic and SFS row counts agreed, statistic indices were consecutive, the observed and simulated headers matched, and SFS totals agreed with per-replicate segregating-site counts. The five existing tests and the two new simulation-stage tests passed.

## Reproducible checks and resume

Use an external run directory with `infile`, `config_yaml` and `timeStamp` set in the corresponding example configuration. From the checkout, set `dils_work` to that directory, `dils_snakefile` to the chosen absolute Snakefile path, and `dils_cores` within the available allocation.

```bash
micromamba run -n dils python -B -m unittest discover -s tests -v
micromamba run -n dils snakemake --snakefile "$dils_snakefile" \
  --directory "$dils_work" --configfile "$dils_work/run.yaml" \
  --cores "$dils_cores" --omit-from targets
```

The test suite includes the simulation-stage checks but excludes complete inference runs. For a restart, inspect a dry run in the same working directory to verify which outputs Snakemake will reuse. After inference reaches PCA, copy the result tree into a separate directory and run the same Snakemake invocation with default targets. Its archive rule deletes the active result tree after packaging. [Installation guide](../installation.md)
