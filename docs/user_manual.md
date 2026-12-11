# DILS user manual

**Installing or running DILS yourself?** See the [installation guide](installation.md).

## 1. Introduction

DILS means **Demographic Inferences with Linked Selection**.

DILS is a DNA-sequence analysis workflow for studying the demographic history of sampled populations or closely related species using Approximate Bayesian Computation (ABC). It compares alternative demographic and genomic models, estimates parameters of the best-supported model, and evaluates whether the inferred model can reproduce the observed data.

DILS is designed to help distinguish the effects of demographic history, gene flow, and linked selection on patterns of polymorphism and divergence. In practice, it can be used for model comparison, parameter estimation, and goodness-of-fit analyses from multilocus FASTA data.

## 2. What DILS Does

DILS can:

- analyse one-population datasets to compare demographic change models such as constant size, expansion, and contraction;
- analyse two-population/species datasets to compare divergence models;
- distinguish isolation models from migration models;
- test whether effective population size varies across loci;
- test whether introgression varies across loci in migration models;
- identify loci potentially associated with barriers to gene flow in two-population migration models.

The workflow first compares demographic and genomic models, then estimates parameters for the best-supported model, and finally performs goodness-of-fit analyses.

## 3. Running DILS

- **Existing web instance.** Open the address provided by your institution or server administrator and select **Submit DILS analysis**. You do not need a local installation.
- **Streamlit on your computer.** After installation, run `./dils web` to submit analyses and explore results archives. An administrator can configure Streamlit to submit analyses to Slurm. [Streamlit setup](installation.md#start-streamlit-locally)
- **Command line.** Set your analysis options in a YAML file and run `./dils my_analysis.yaml`. DILS selects the workflow for one or two populations. You can run DILS on your own computer or on a computing cluster. [Command-line instructions](installation.md#run-snakemake-from-the-command-line) · [Running on a computing cluster](cluster_deployment.md#part-i-command-line)

Typical workflow:

1. Upload a FASTA file.
2. Let DILS detect population/species names from FASTA headers.
3. Choose a 1-population or 2-population analysis.
4. Select focal populations/species and, optionally, an outgroup.
5. Configure filtering and prior options.
6. Enter an email address if the server administrator has enabled local notification files. The app does not send email.
7. Click **Submit DILS analysis**.
8. Check the status page, which updates automatically while the analysis runs.
9. Download the final `.tar.gz` archive.
10. Open the archive in **Results viewer**.

The web form saves the analysis settings and starts the analysis locally or submits it to Slurm, depending on how the app is configured. Use **Results viewer** to explore the archive and **Help** for a quick reference.

## 4. FASTA Input Format

DILS expects one FASTA file containing all sequences for all loci, individuals, alleles, and populations/species.

The same FASTA file can contain populations/species that are not used in a specific analysis. After upload, the interface detects population/species names from headers and lets the user choose which ones to analyse.

Align homologous nucleotide positions within each locus. Missing data should be encoded with `N`, and gaps can be encoded with `-`. If sequence data are missing for a locus, individual, allele, or population/species, keep the corresponding FASTA entry when possible and fill the unavailable sequence with `N` characters.

Each sequence header must follow this structure:

```text
>locus|population_or_species|individual|allele
```

Example:

```text
>Hmel210004_196|chi|chi.CJ560|allele1
NNNNNNNGGCCAGTATTATCTACGCACGTGTTAGACACCTCNACTGGTCAGCCAGGAAGTGGAATTTTCGTCGAATTATACAAA

>Hmel210004_196|chi|chi.CJ560|allele2
NNNNNNNGGCCAGTATTATCTACGCACGTGTTAGACACTTCNACTGGTCAGCCAGGAAGTGGAATTTTCGTCGAATTATACAAA
```

In this example:

- `Hmel210004_196` is the locus name;
- `chi` is the population/species name;
- `chi.CJ560` is the individual name;
- `allele1` and `allele2` identify alleles.

The interface uses the second field, `population_or_species`, to detect selectable populations/species.

## 5. Analysis Configuration

The web form generates the YAML configuration used by DILS. Users normally configure analyses through the interface rather than editing YAML manually.

Main fields:

- `region`: genomic region type, usually `coding` or `noncoding`.
- `nspecies`: number of populations/species analysed, `1` or `2`.
- `nameA`: focal population/species for one-population analyses, or first population/species for two-population analyses.
- `nameB`: second population/species for two-population analyses.
- `nameOutgroup`: optional outgroup; use `NA` when no outgroup is used.
- `useSFS`: set to 1 to include the joint site frequency spectrum (jSFS) among the candidate statistics for two-population model comparison and parameter estimation, or 0 to omit it from those analyses. Goodness of fit (GOF) and principal component analysis (PCA) still use the site frequency spectrum (SFS).
- `lightMode`: light mode uses fewer simulations for model comparison and parameter estimation and fewer trees for model comparison. It is useful for checking a dataset, exploring settings or running a pilot analysis. The web interface uses light mode. Command-line users can set `lightMode: false` for standard mode.
- `population_growth`: for two-population analyses, whether population size is constant or variable.
- `modeBarrier`: for two-population analyses, the modelling mode for heterogeneous introgression, such as beta or bimodal.
- filtering parameters: thresholds used to remove poorly covered or unsuitable loci.
- prior bounds: parameter ranges explored by ABC.

## 6. Filtering Options

Filtering controls which loci are retained for analysis.

- `max_N_tolerated`: maximum proportion of `N` or gaps in the full input sequence for a locus. Sequences above this threshold are ignored.
- `Lmin`: minimum effective length of a locus after site filtering. It counts usable nucleotide positions in noncoding regions and the estimated number of synonymous sites in coding regions.
- `nMin`: number of chromosome copies to sample per locus in each focal population. DILS treats each FASTA sequence record as one copy. If any focal population has fewer than `nMin` eligible copies after the sequence-level missing-data filter, the locus is excluded.

DILS treats gaps (`-`) as missing data (`N`), including in outgroup sequences. If no loci pass the filters, DILS stops and reports the filtering criteria.

For noncoding sequences, DILS considers the whole alignment. It counts sites with one or two observed bases and no missing data among the sampled copies. If you use an outgroup, its consensus base must match one of the observed bases.

For coding sequences, DILS removes the final triplet as a precaution, even if it is a sense codon, and trims any remaining trailing bases that do not form a complete triplet. It considers codon positions with one or two different sense codons and no missing data. If you use an outgroup, its consensus codon must match one of the observed codons. Variation contributes to the segregating-site count only when two observed codons encode the same amino acid. The effective length used for `Lmin` sums synonymous-site weights across eligible codon positions. It includes positions without a synonymous polymorphism and can be fractional.

DILS draws `nMin` eligible copies per locus and focal population, without replacement. For example, five diploid individuals can provide ten copies at a locus. With `nMin = 8`, DILS draws eight copies if all ten pass the missing-data filter. A locus with only seven eligible copies in either focal population fails this filter. Increasing `nMin` gives finer resolution of allele frequencies at retained loci but can leave fewer loci for the analysis. The draw is independent for each locus and population. DILS does not enforce diploid allele pairing or require the same individuals across loci. Odd sample sizes are allowed.

An outgroup must have at least one eligible sequence at a locus. DILS draws the consensus base at each position from the nonmissing outgroup bases when available. Repeated analyses can differ because of random subsampling, outgroup consensus, and randomness in simulation and inference.

## 7. Prior Options

Prior options define the parameter space explored by DILS.

- `mu`: baseline mutation rate per site per generation. With an outgroup, DILS uses relative divergence to scale the mutation rate across loci. Without an outgroup, loci share the same per-site mutation rate.
- `rho_over_theta`: ratio of recombination rate to mutation rate. DILS multiplies the mutation rate by this ratio to set the corresponding recombination rate for simulations. Use estimates appropriate to the organism and genomic regions under study when available.
- `N_min` / `N_max`: lower and upper bounds for effective population sizes.
- `Tchanges_min` / `Tchanges_max`: lower and upper bounds for demographic change time in one-population analyses.
- `Tsplit_min` / `Tsplit_max`: lower and upper bounds for split time in two-population analyses.
- `M_min` / `M_max`: lower and upper bounds for migration/introgression parameters in two-population models with gene flow.

Use independent evidence where possible, such as estimates of effective population size or dates of population splits or size changes. Enter times in generations and check the migration scale in the parameter table below. Choose bounds wide enough to cover plausible values. A posterior concentrated at a bound can indicate that the range cuts off plausible values or that the model fits poorly. A broad posterior, or one that closely follows the prior, can indicate that the data provide little information about the parameter. Check how the estimates and goodness of fit respond to plausible alternative bounds.

## 8. Compared Demographic Models

### One Population/Species

- **Constant**: a single panmictic population with constant effective size over time.
- **Expansion**: the current population is larger than in the past, with a demographic change at time `Tdem`.
- **Contraction**: the current population is smaller than in the past, with a demographic change at time `Tdem`.

### Two Populations/Species

- **SI, strict isolation**: an ancestral population splits into two populations at time `Tsplit`, with no subsequent gene flow.
- **AM, ancestral migration**: daughter populations exchange genes after the split, then stop exchanging genes at time `Tam`.
- **IM, isolation with migration**: daughter populations continuously exchange genes after the split until the present.
- **SC, secondary contact**: daughter populations first evolve in isolation, then resume gene exchange at time `Tsc`.

An outgroup can help distinguish ancestral from derived alleles and unfold the SFS. Incomplete lineage sorting can make the outgroup unreliable for identifying the ancestral allele.

## 9. Compared Genomic Models

DILS relaxes the assumption that all loci share the same demographic history.

For all demographic models, DILS compares:

- **N-homo**: effective population size is homogeneous across loci.
- **N-hetero**: effective population size varies across loci, modelled with a Beta distribution.

For demographic models with migration, DILS also compares:

- **M-homo**: introgression rate is homogeneous across loci.
- **M-hetero**: introgression rate varies across loci.

Under a **beta model**, variation in introgression is modelled with a Beta distribution. Under a **bimodal model**, loci can be allocated to classes with high or reduced introgression. Loci inferred to have reduced introgression can be interpreted as candidate genomic barriers to gene flow, subject to biological validation.

## 10. Model Parameters

| Parameter | Meaning |
| --- | --- |
| `N` | Current effective population size in a one-population model, in diploid individuals. |
| `Npast` | Effective population size before expansion or contraction, in diploid individuals. |
| `Tdem` | Time of expansion or contraction in a one-population model, in generations before the present. |
| `Na` | Effective size of the ancestral population, in diploid individuals. |
| `N1` / `N2` | Effective size of population 1 and population 2, in diploid individuals. |
| `shape_N_a` / `shape_N_b` | Alpha and beta shape parameters of the Beta distribution used when effective population size is heterogeneous across loci. |
| `Tdem1` / `Tdem2` | Time of demographic change in population 1 or 2, in generations. |
| `founders1` / `founders2` | Size before the change in each daughter population, expressed as a fraction of the ancestral effective size `Na` in variable-size two-population models. |
| `Tsplit` | Time at which the ancestral population splits into two populations, in generations. |
| `Tsc` | Time of secondary contact, when two previously isolated populations start exchanging genes again, in generations before the present. |
| `Tam` | Time at which ancestral migration stops, in generations before the present. |
| `M12` / `M21` | Scaled migration rates from population 2 to 1 and from population 1 to 2. Each rate is `4 × Nref × m`, where `Nref` is the reference effective size and `m` is the fraction of the receiving population made up of migrants per generation. |
| `nBarriersM12` / `nBarriersM21` | Number of barrier loci in each direction under the bimodal M-hetero model. These parameters describe counts across loci. |
| `shape_M12_a` / `shape_M12_b` | Alpha and beta shape parameters of the Beta distribution for introgression from population 2 to 1. |
| `shape_M21_a` / `shape_M21_b` | Alpha and beta shape parameters of the Beta distribution for introgression from population 1 to 2. |

## 11. Summary Statistics

| Category | Statistic | Meaning |
| --- | --- | --- |
| General | `dataset` | Name of the target locus. |
| Summarized jSFS | `sf_avg` | Fraction of sites with a fixed difference between the populations/species. |
| Summarized jSFS | `sxA_avg` / `sxB_avg` | Fraction of sites with a polymorphism specific to each population/species. |
| Summarized jSFS | `ss_avg` | Fraction of sites with a polymorphism shared between the populations/species. |
| Summarized jSFS | `successive_ss_avg` | Maximal number of successive shared polymorphic sites in the target locus. |
| Summarized jSFS | `ss_sf` | `1` if the target locus has at least one shared polymorphism and one fixed difference; `0` otherwise. |
| Summarized jSFS | `ss_noSf` | `1` if the target locus has at least one shared polymorphism but no fixed difference; `0` otherwise. |
| Summarized jSFS | `noSs_sf` | `1` if the target locus has no shared polymorphism but at least one fixed difference; `0` otherwise. |
| Summarized jSFS | `noSs_noSf` | `1` if the target locus has no shared polymorphism and no fixed difference; `0` otherwise. |
| Polymorphism | `piA_avg` / `piB_avg` | Pairwise nucleotide diversity π for each population/species. |
| Polymorphism | `thetaA_avg` / `thetaB_avg` | Watterson's θ for each population/species. |
| Tajima's D | `DtajA_avg` / `DtajB_avg` | Tajima's D for each population/species. |
| Differentiation and divergence | `divAB_avg` | Raw divergence Dxy between populations/species. |
| Differentiation and divergence | `netdivAB_avg` | Net divergence Da between populations/species, computed as Dxy - (piA + piB) / 2. |
| Differentiation and divergence | `FST_avg` | FST measured as 1 - πS / πT, where πS is average within-population diversity and πT is total diversity. |

Key references for these statistics include Nei (1987), Nei and Li (1979), Tajima (1983, 1989), Watterson (1975), and Wright (1943).

The mean and standard deviation of Tajima's D across loci for both populations are candidate statistics at every two-population hierarchical model comparison. [Predictor inventory and aggregation](development/SUMMARY_STATISTICS_AUDIT.md)

RNAseqFGT applies the four-gamete test to the original FASTA as a separate recombination diagnostic. Records with the same locus are pooled across populations, and the `Species` column gives the first record's population label. These results are not used for demographic inference. The recombination test does not use the sequences selected by `nMin`. The effects of ploidy and phasing on DILS results have not yet been fully evaluated. [RNAseqFGT limits](../RELEASE_NOTES.md#validation-and-limitations)

## 12. Submission, Status, and Resources

The status updates while you view an active analysis. For local analyses, you can stop Streamlit and return to the analysis through **Existing runs** after restarting it. For Slurm analyses, you can also select **Refresh job status**.

Common statuses:

- `submitted`: Your analysis has been submitted successfully.
- `pending`: Your analysis is waiting for computing resources.
- `running`: Your analysis is running.
- `completed`: the job completed successfully and the final archive exists.
- `failed`: The analysis failed, exceeded its time limit or was cancelled.
- `completed_missing_archive`: Slurm completed successfully, but the expected results archive was not found.
- `unknown`: DILS could not determine the current status of the analysis.

The archive is downloadable when present, including when the scheduler state is unknown. On some clusters, the status of completed analyses is only available for a limited time.

The CPU budget covers the whole analysis. Simulations can run at the same
time, and random forest calculations can use multiple CPUs. Light mode
reduces the number of simulations and model-comparison trees independently
of the CPU budget. Local analyses default to two CPUs and can run with one.
Use `--cores` on the command line or when starting the local web interface.
Large reference tables can require substantial RAM. On a shared Slurm web
service, the administrator sets the CPU and memory allocations. The uploaded
FASTA may be deleted automatically after successful completion if this is
enabled by the administrator.

Administrators can find instructions for [deploying the DILS web interface](cluster_deployment.md#part-ii-web-interface).

## 13. Email Notifications

DILS saves notification messages locally but does not send emails. If notifications are enabled, you can find the `.eml` files in the run's `metadata/notifications/` directory.

The app requires an **Email address** before submission when notifications are enabled. It uses this address as the recipient in the local file. The files can record:

- successful submission;
- successful completion;
- failure or missing archive.

Check the run status and download available results from the interface.

## 14. Results Archive

The final output of a completed DILS analysis is a `.tar.gz` results archive.

After completion, the archive can be downloaded from the Submit page. The same archive can be loaded in the **Results viewer** without manual extraction.

Keep this archive if you want to reopen, share, or archive the analysis results.

## 15. Results Viewer

### Model comparison

DILS uses approximate Bayesian computation with random forests (ABC-RF) to compare groups of models, then compares more specific alternatives along the selected branch. In the two-population hierarchy, for example, the branch without ongoing migration can still include ancestral migration. Read each result in the context of the alternatives compared at that step.

A forest vote is one tree's classification of the observed data. The winning class receives the most votes. The posterior model probability estimates how likely the selected class is to be correct, based on classification errors in simulated data. The fraction of votes is a separate quantity. A narrow vote margin or low posterior support warrants caution. Each subsequent comparison depends on the outcome of the previous one. Parameter estimates are conditional on the selected model, so their uncertainty does not include uncertainty about which model was selected.

When ongoing heterogeneous migration is selected, the locus-specific comparison can classify loci as compatible with migration or isolation. Loci assigned to isolation are candidates for barriers to gene flow under the fitted model. The assignment alone does not establish a barrier mechanism or identify a causal variant. If the selected model assumes no ongoing migration or homogeneous migration across loci, all loci receive the same classification. This does not constitute independent evidence for each locus.

### Parameter estimates

Compare the prior, which describes values explored before fitting, with the posterior, which describes values supported by the observed summary statistics under the selected model. Use the spread of the distribution and the reported intervals, where available, to assess uncertainty. A point estimate alone can hide a wide range of plausible values.

The **optimized posterior** comes from later rounds of simulation and estimation informed by earlier estimates. It uses the same observed data. Compare it with the first posterior and use the goodness-of-fit results to check whether the later estimates better reproduce the observed patterns.

The **Parameters** tab shows three tables when the archive has the estimates.

- **Random forest — posterior estimates** shows the saved posterior mean and
  the 2.5% and 97.5% quantiles. These bounds leave 2.5% of the estimated
  posterior probability in each tail.
- **Neural network — posterior** shows the median and an approximate 95%
  highest posterior density (HPD) interval from the first posterior samples.
- **Neural network — optimized posterior** uses the same summary for the
  later posterior samples.

For the neural network tables, DILS finds the shortest interval containing at
least 95% of the saved samples. The interval describes uncertainty under the
chosen model. The tables and histograms use the same units. Population sizes
are in diploid individuals and times are in generations when the archive
provides the reference size needed for conversion. Migration retains the
scaled rate `4 × Nref × m`. Founder values are fractions of `Na`, Beta shape
parameters have no units, and barrier counts are in loci. An absolute founder
size would require paired draws of the founder fraction and ancestral size.

The **Overview** and **Observed statistics** tabs show the analysed populations, retained loci, settings and per-locus statistics.

## 16. Goodness of Fit

Goodness-of-fit analyses ask whether simulations under the selected model and estimated parameters reproduce features of the observed data. The principal component analysis (PCA) places the observed dataset alongside simulations from the prior, posterior and optimized posterior. If the observed point lies apart from the posterior simulations, the fitted model may miss important features of the data. Overlap on the displayed axes alone does not establish a good fit.

Inspect the statistic-by-statistic comparisons and SFS plots to see which features differ. For example, a model might reproduce average diversity but predict fewer shared polymorphisms than observed. Check the direction and magnitude of discrepancies as well as the reported p-values adjusted for false discovery rate. Where both posterior stages are available, compare their predictive fit.

## 17. Example Data

To explore the plots without submitting a job, open the [bundled Darling/Lighthouse results archive](../example/byWQxjtdnp.tar.gz) in **Results viewer**. For an analysis with the example FASTA, follow the [example data instructions](../example/tuto.txt) and the submission steps in [Running DILS](#3-running-dils).

## 18. Troubleshooting for Users

| Problem | What to Check |
| --- | --- |
| FASTA upload fails | Confirm the file is a plain FASTA file and is within the server upload limit. |
| No populations are detected | Check that headers follow `>locus\|population_or_species\|individual\|allele`. |
| Wrong population names appear | Check the second field of each FASTA header. This field defines the detected population/species name. |
| Analysis fails | For a local web run, check **Existing runs** and the analysis logs. On a shared service, give the administrator the run ID and the error shown. |
| Archive is missing | Check the final analysis status. For a local run, check its logs for an error while creating the archive. On a shared service, give the administrator the run ID. |
| Expected an email notification | Streamlit writes local `.eml` files when notifications are enabled. Check run status in the interface. |
| Results viewer cannot load archive | Upload the final DILS `.tar.gz` archive, not an extracted folder or intermediate file. |

For differences from earlier DILS versions, including stochastic reproducibility and when to regenerate observed and reference tables together, see the [maintenance release notes](../RELEASE_NOTES.md#compatibility-and-reproducibility).

For questions about DILS or interpreting results, use the [DILS discussion group](https://groups.google.com/g/dils---demographic-inferences-with-linked-selection).

## 19. References

- Galtier, N., Roux, C., Rousselle, M., Romiguier, J., Figuet, E., Glemin, S., Bierne, N. & Duret, L. (2018). Codon usage bias in animals: disentangling the effects of natural selection, effective population size, and GC-biased gene conversion. *Molecular Biology and Evolution*, 35(5): 1092-1103.
- Hudson, R. (2002). Generating samples under a Wright-Fisher neutral model of genetic variation. *Bioinformatics*, 18: 337-338.
- Hudson, R. R. & Kaplan, N. L. (1985). Statistical properties of the number of recombination events in the history of a sample of DNA sequences. *Genetics*, 111(1): 147-164.
- Langmead, B. & Salzberg, S. L. (2012). Fast gapped-read alignment with Bowtie 2. *Nature Methods*, 9(4): 357.
- Li, H., Handsaker, B., Wysoker, A., Fennell, T., Ruan, J., Homer, N., Marth, G., Abecasis, G. & Durbin, R. (2009). The Sequence Alignment/Map format and SAMtools. *Bioinformatics*, 25(16): 2078-2079.
- Nei, M. (1987). *Molecular Evolutionary Genetics*. Columbia University Press.
- Nei, M. & Li, W-H. (1979). Mathematical model for studying genetic variation in terms of restriction endonucleases. *PNAS*, 76: 5269-5273.
- Ross-Ibarra, J., Wright, S. I., Foxe, J. P., Kawabe, A., DeRose-Wilson, L., et al. (2008). Patterns of polymorphism and demographic history in natural populations of *Arabidopsis lyrata*. *PLoS ONE*, 3(6): e2411.
- Roux, C., Fraisse, C., Romiguier, J., Anciaux, Y., Galtier, N. & Bierne, N. (2016). Shedding light on the grey zone of speciation along a continuum of genomic divergence. *PLoS Biology*, 14(12): e2000234.
- Tajima, F. (1983). Evolutionary relationship of DNA sequences in finite populations. *Genetics*, 105(2): 437-460.
- Tajima, F. (1989). The effect of change in population size on DNA polymorphism. *Genetics*, 123(3): 597-601.
- Tsagkogeorga, G., Cahais, V. & Galtier, N. (2012). The population genomics of a fast evolver: high levels of diversity, functional constraint, and molecular adaptation in the tunicate *Ciona intestinalis*. *Genome Biology and Evolution*, 4(8): 740-749.
- Watterson, G. A. (1975). On the number of segregating sites in genetical models without recombination. *Theoretical Population Biology*, 7(2): 256-276.
- Wright, S. (1943). Isolation by distance. *Genetics*, 28: 114-138.
