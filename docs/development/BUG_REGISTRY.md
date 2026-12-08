# DILS reported issues

Opened on 7 December 2026 at baseline `42c3cf905c538d6c7c7b1f91aec82c70e6c4bf6f`. Each entry records its evidence and pending checks.

## BUG-001 · Noncoding FASTA with an outgroup

**Status** · Historical report not reproduced. Current branch selection verified.

Both preprocessors dispatch on outgroup presence and then select the region explicitly. The two-population outgroup path uses its noncoding, base-by-base loop for `region: noncoding`. The branch split is already present in the earliest available Git revision, `c82adcb`. Available history did not establish the reported faulty revision or the date of a fix. [One-population preprocessor](../../bin/fasta2ABC_1pop.py#L634) · [Two-population preprocessor](../../bin/fasta2ABC_2pops.py#L689)

The regression uses one 39-base alignment with six copies per population, one outgroup sequence, and a terminal stop codon. The fixture has a synonymous GCT/GCC change, a nonsynonymous GCT/GTT change and an outgroup-only third-base change at an invariant ingroup codon. All eight cases retained one locus. At D4e, before BUG-013 was fixed, the terminal trim left 36 positions in both regions before outgroup filtering. The table records the D4e results. The current regression expects three additional noncoding positions and the same polymorphic sites.

| Populations | Region | Outgroup | Expected and observed effective sites | Expected and observed polymorphic sites | Nonzero SFS bins, each with count 1 |
|---:|---|---|---:|---:|---|
| 1 | Coding | Absent | 12 | 1 | `fA1` |
| 1 | Coding | Present | 11 | 1 | `fA5` |
| 1 | Noncoding | Absent | 36 | 2 | `fA1`, `fA2` |
| 1 | Noncoding | Present | 35 | 2 | `fA2`, `fA5` |
| 2 | Coding | Absent | 12 | 1 | `fA1_fB2` |
| 2 | Coding | Present | 11 | 1 | `fA5_fB4` |
| 2 | Noncoding | Absent | 36 | 2 | `fA1_fB2`, `fA4_fB0` |
| 2 | Noncoding | Present | 35 | 2 | `fA5_fB4`, `fA2_fB6` |

At the synonymous site the GCC counts are 1 in A and 2 in B. The outgroup is GCC, so the derived GCT counts are 5 and 4. At the nonsynonymous site the outgroup is GCT, so the derived GTT counts are 2 and 6. The no-outgroup checks accept either allele labeling in the intermediate alignment and require the expected folded SFS. With an outgroup the invariant codon or base carrying an outgroup-only allele is ineligible, accounting for the difference of one effective site.

Hand-counted unlike pairs for A were 5 of 15 in coding and 13 of 15 in noncoding. B had 8 of 15 in both modes. Cross-population differences summed to 14 across 36 A–B pairs in coding and 38 across 36 in noncoding. The regression checks these values per effective site, Watterson's estimates and Tajima's D, plus all other reported locus and global summary fields against the fixture expectations. Alignment trimming, gap handling, sampling, rate scaling and outgroup consensus code were left as found. All 18 automated tests passed in the locked environment. [Region regression and independent expectations](../../tests/test_fasta_region_selection.py)

## BUG-002 · SFS use in hierarchical model comparison

**Status** · Fixed, regression passed.

`Snakefile_2pop` reads YAML `useSFS` and passes it to the model comparison script. The script previously appended SFS columns to all training and observed tables and added their indices to the first `ss_2_remove` list when `useSFS=0`. Each later comparison rebuilt the list from its training subset and omitted that exclusion. The fix appends SFS predictors only when `useSFS=1`, before any comparison. The variance filters, classifier settings and observed SFS report are unchanged. [Snakefile](../../bin/Snakefile_2pop) · [Model comparison script](../../bin/model_comp_2pop_allModels.R)

The regression captures training and observation columns at the ABC-RF boundary and forces the migration, isolation/AM and isolation/SI paths. Before the fix, each path failed with SFS disabled. After the fix, all six path/flag cases and all 15 automated tests passed. On the preserved D2 tables, the audit reached all eight comparison sites and found 26 matching summary-statistic columns at each. With SFS disabled, the first comparison contained zero SFS bins before the fix and the seven later comparisons contained 27 each. After the fix all eight contained zero. With SFS enabled, the same 27 bins survived each comparison before and after the fix. [Regression](../../tests/test_model_comparison_sfs.py) · [D2 reference tables](END_TO_END_VALIDATION.md)

All five parameter-estimation rules already forward the flag to `get_posterior` through `estimates_2pop_best.R`. A D2 input check at the first regression-forest prediction found 28 summary columns in training and observation under both settings, with zero SFS bins when disabled and 25 when enabled. The enabled estimator excludes `fA0_fB0`, `fA1_fB0` and `fA0_fB1` before variance filtering on both sides. Locus-specific comparison uses summary statistics. Goodness-of-fit reports and the PCA input use SFS independently of the flag. [Estimator](../../bin/estimates_2pop_best.R) · [Predictor selection](../../bin/get_parameters_2pop.R) · [Locus-specific comparison](../../bin/model_comp_2pop_locus.R) · [Goodness of fit](../../bin/gof_2pop.R)

## BUG-003 · Variance filters may discard informative predictors

**Status** · Fixed in all three active model classifiers. Regression passed.

Each fit excludes exactly constant raw predictors and keeps varying predictors regardless of within-class variance. The shared helper applies the MASS centered-SD tolerance separately to LDA inputs, projects training and observed data with the same fit, and appends the axes before ABC-RF. The existing forest and posterior probability procedures use the augmented data with internal LDA disabled. If no valid axis is available, the helper reports the reason and uses the retained raw predictors. Collinearity warnings and unrelated errors remain visible.

Seeded ordinary-table tests matched internal LDA scores, allocations, OOB error, votes and posterior probabilities exactly. Synthetic class separators stayed available to the forest, including at a small pooled scale. The full preserved D2 reference batches ran through both hierarchies, with both SFS settings checked in the two-population run. A separate synthetic check exercised heterogeneous-migration locus classification. [Shared helper](../../bin/model_comparison_lda.R) · [Implementation and validation](VARIANCE_LDA_AUDIT.md#d4j-bis--implemented-correction)

## BUG-004 · Monolocus simulation count

**Status** · Fixed, regression passed.

The locus-specific classifier uses one shared monolocus training table per class. For each class, the prior generator uses the observed `bpfile` only to compute median locus inputs and rewrites its private copy to one locus (`nLoci = 1`). It samples `nMultilocus` posterior rows with replacement and writes that many prior rows and simulator parameter lines. This gives one simulator record and one row each in `ABCstat.txt` and `ABCjsfs.txt` per draw. The two classes use the selected heterogeneous migration model, with the migration rates set to zero for the isolation class. The active Snakefile requests 10,000 draws per class for this path. [Snakefile](../../bin/Snakefile_2pop#L513) · [Monolocus prior generator](../../bin/priorgen_gof_2pop_test_monolocus.py#L75) · [Summary calculator](../../bin/mscalc_2pop_SFS.py#L455)

The launcher previously multiplied the requested replicates by the number of input loci in both commands. With eight draws and three loci it requested 24 records per class and supplied eight parameter lines. Native `msnsam` emitted eight records and exited at EOF with status 0 and no diagnostic. With one input locus, all counts were eight. The launcher now passes `nmultilocus` directly for both classes. Regression runs with one and three loci verified eight requested replicates, prior rows, emitted records, summary rows and spectrum rows per class for constant-growth IM and variable-growth SC. An overall isolation model still creates empty training placeholders. All 17 automated tests passed in the locked environment. [Launcher](../../bin/submit_simulations_2pop_test_monolocus.py) · [Simulator EOF handling](../../msnsam/msnsam.c#L164) · [Regression](../../tests/test_monolocus_counts.py)

The downstream R classifier combines the two class tables and takes the observed loci as prediction rows. It removes the dataset ID and applies its existing feature filters. A small end-to-end classifier check used 32 records per class and obtained 64 training rows with 13 retained predictors plus the class label for either one or three observed loci. The isolation shortcut assigned one label per observed locus without fitting a forest. [Locus classifier](../../bin/model_comp_2pop_locus.R#L58)

## BUG-005 · Bash recombination scripts invoked using sh

**Status** · Fixed, regression passed.

Both original rules produced a false long-line warning and completed successfully under dash. The Bash invocation exposed an invalid top-level `return` and allowed a failed native run to copy a partial table. Both rules now invoke Bash, propagate failures and preserve successful native output, including biological `NA` values. [Recombination regression](../../tests/test_recombination.py) · [D1b validation](OBSERVED_DATA_VALIDATION.md)

## BUG-006 · Slurm status tracking without accounting

**Status** · Fixed, regression passed. The controller fallback is limited to retained job records.

D3a reproduced the disabled-accounting error that blocked archive discovery. D3b keeps ordinary `sacct` primary and uses `scontrol show job` when accounting cannot supply a job state. Refresh preserves previously observed terminal states and checks for an archive independently. An expired job with no recorded terminal state is shown as unknown. [Run manager](../../streamlit/run_manager.py) · [D3 validation](STREAMLIT_SLURM_VALIDATION.md)

## BUG-007 · Incorrect two-population configuration example

**Status** · Fixed, regression passed.

The duplicated one-population example was replaced with the two-population configuration documented in the README. Both examples round-trip through the current Streamlit YAML serializer and build their respective Snakemake DAGs after path substitution. [Two-population example](../../bin/example_config_2pop.yaml) · [Configuration regression](../../tests/test_example_configs.py)

## BUG-008 · Zero retained loci produce a summary-calculator traceback

**Status** · Fixed in both preprocessing workflows.

Both preprocessors report a nonzero exit with the input path, region, `max_N_tolerated`, minimum eligible copy count `nMin`, requested outgroup and effective-site threshold `Lmin`. They fail either when no locus satisfies sequence eligibility or when site selection leaves no eligible locus, before serializing an empty `bpfile`. A zero mean ingroup–outgroup divergence is reported only if a locus passes site filtering and actually needs the rate scalar. This preserves the scaling rule and lets an empty dataset report the appropriate filter error. The regression checks both populations, both regions and outgroup settings, and verifies that the observed Snakemake targets stop before summary calculation. [One-population preprocessor](../../bin/fasta2ABC_1pop.py) · [Two-population preprocessor](../../bin/fasta2ABC_2pops.py) · [Regression](../../tests/test_zero_retained_loci.py)

## BUG-009 · Historical RNAseqFGT fixture differs at Contig74

**Status** · Evidence confirmed. Historical fixture and current executable preserved.

Direct execution on the bundled turtle FASTA reproduced exactly one differing cell across five loci. Historical `Contig74` has `NbRec=0`. The current executable reports `NA`. The two biallelic positions at 1101 and 1221 have counts `N=18, G=1, T=1` and `N=16, C=3, T=1`, respectively. The sole SNP pair fails the current non-singleton criterion, so the count is untestable under that rule. Coverage stays `0.2`. Available Git history does not identify the provenance of the historical value. [D1b evidence](OBSERVED_DATA_VALIDATION.md#rnaseqfgt-and-the-shell-correction) · [FGT implementation](../../RNAseqFGT_src/RNAseqFGT_analysis.c) · [Historical TSV](../../RNAseqFGT_src/test.out)

## BUG-010 · RNAseqFGT pools sequences under the first population label

**Status** · Pooled scope documented. A display clarification is proposed.

The recombination wrappers send the original FASTA to RNAseqFGT. The native reader groups contiguous records by locus ID and pools individuals from those records. It prints the population/species label from the first record in the group's `Species` field. In the D2 two-population output, loci with three Darling and three Lighthouse individuals reported `N_individuals=6` under `Species=Darling`. If outgroup records share that locus in the raw FASTA, they are also eligible for the native analysis. DILS inference filtering and `nMin` do not define the native sample. [Native report writer](../../RNAseqFGT_src/RNAseqFGT.c#L56) · [Native locus reader](../../RNAseqFGT_src/RNAseqFGT_seq_reading.c#L78) · [Wrapper](../../bin/RNAseqFGT.sh)

Both D2 archives contain `results_recombination.txt`. Streamlit's archive parser and results tabs do not consume this TSV, and the active inference reports do not use it as a predictor. For any future display, use “Pooled RNAseqFGT results by locus (raw FASTA)” and explain that `Species` is the first FASTA population label. This clarification could be added without changing the historical TSV schema or native behavior. [Streamlit archive parser](../../streamlit/results/parsers.py#L237) · [Predictor audit](SUMMARY_STATISTICS_AUDIT.md#predictor-inventory)

## BUG-011 · One-population observed locus rows have a trailing empty field

**Status** · Fixed in the one-population locus TSV writer.

The old writer added a tab after `DtajA_avg` even though the header names five columns. On all 24 preserved D2 one-population rows, removing only the terminal tab gave identical parsed values and names in base R's `read.table` (used by the classifier and legacy viewer) and Streamlit's Pandas reader with `index_col=False`. The writer now emits the same five fields and numerical formatting without the delimiter after the last field. The observed-target regression checks the exact header and row width. Historical archives are preserved. All 26 D4k automated tests passed in the locked environment. [Writer](../../bin/mscalc_1pop_observedDataset_SFS.py) · [R consumer](../../bin/model_comp_1pop_allModels.R#L56) · [Streamlit reader](../../streamlit/results/parsers.py#L105) · [Regression](../../tests/test_observed_statistics.py)

## BUG-012 · Missing-data filter and gap documentation differ

**Status** · Fixed in both preprocessors. Gaps follow the existing missing-nucleotide convention.

The user manual permits gaps encoded as `-` and says `max_N_tolerated` counts both `N` and gaps. Before the correction, both preprocessors passed raw sequences to a filter that counts only uppercase `N` and divides by the full sequence length before trimming or subsampling. The same filter applies to the outgroup when requested. `nMin` samples from the surviving ingroup sequences, so previously gaps could leave extra candidates eligible or allow a locus to survive when the equivalent `N` input fell below `nMin`. The outgroup has a presence requirement and is not subsampled to `nMin`. [Manual](../user_manual.md#6-filtering-options) · [One-population sequence filtering](../../bin/fasta2ABC_1pop.py#L145) · [Two-population sequence filtering](../../bin/fasta2ABC_2pops.py#L154)

Before the correction, paired synthetic alignments were run through all eight combinations of one or two populations, coding or noncoding, and with or without an outgroup. The fixture used 12 GCT codons plus a terminal TAA, six sequences per ingroup, `nMin=6`, `Lmin=6` and a missing-data threshold of 0.1. A third-position C at the second codon in one copy per ingroup supplied a genuine synonymous SNP in each locus. Paired changes replaced `N` with `-` at the same positions. A single mask was placed at the third base of the third codon. The threshold fixture masked five third positions in one sequence. The mixed outgroup fixture used one masked and one clean outgroup copy. The input fixture and per-locus SFS checks were run independently of the scientific code.

| Paired case | Pre-fix behavior in both population configurations | Scientific consequence |
|---|---|---|
| Five masks in one of six ingroup copies | Five of 39 bases exceeds 0.1. With `N`, the copy and locus were lost under `nMin=6`. With gaps, the locus survived in all four region/outgroup combinations. Coding kept seven effective synonymous sites and one genuine SNP. Noncoding kept 36 sites and reported six SNPs, five from gaps. | Inconsistent eligibility and SNP/SFS inflation. |
| One ingroup mask at an otherwise invariant base | Coding excluded the codon for either marker, retaining 11 effective synonymous sites and one genuine SNP. Noncoding gave 35 sites and one SNP with `N`, versus 36 sites and two SNPs with a gap, with or without an outgroup agreeing with the clean ingroup base. The added bin was `fA1` or `fA1_fB0`. | A gap can inflate usable length and create a false singleton. |
| One ingroup mask at an already polymorphic base | Coding excluded the triplet for either marker. Noncoding excluded the site with `N` and also excluded the gap case because the two real bases plus the gap made three symbols. | A real substitution can be lost when a gap makes an otherwise biallelic site appear triallelic. |
| All ingroup copies masked at one base | Coding excluded the triplet for either marker. Noncoding excluded an all-`N` site and counted an all-gap site as usable when there was no outgroup or when the outgroup also had a gap. | Usable length can include a column with zero nucleotide observations, even without a false SNP. |
| Outgroup-only mask at an invariant ingroup base | Both markers caused the site or triplet to be excluded from SNP analysis. With an ingroup gap at that same position, the noncoding branch can instead accept the outgroup gap as ancestral. It then produced `fA5` or `fA5_fB6` from the real bases opposite a gap. The mixed outgroup run also demonstrated a gap being selected despite a clean outgroup copy being available. | A gap can change which sites pass and how alleles are polarized. |
| Five masks in the sole outgroup copy | The `N` version lost the locus when an outgroup was required. The gap version retained it, with seven effective synonymous sites or 31 usable noncoding sites. | Gaps affect outgroup eligibility separately from site filtering. |

Coding rejects an ingroup gap-containing triplet because it is absent from the codon table. Noncoding checks for `N` and counts distinct symbols, so before normalization a gap could be treated as an allele. With an outgroup the noncoding branch also requires the consensus symbol to appear among the ingroup symbols. Accepted symbols are encoded as binary in the intermediate alignment, so the SFS calculator receives the gap-derived allele as a normal allele count. [One-population coding and noncoding](../../bin/fasta2ABC_1pop.py#L333) · [Two-population coding and noncoding](../../bin/fasta2ABC_2pops.py#L369) · [Noncoding outgroup filter](../../bin/fasta2ABC_2pops.py#L733)

Outgroup consensus draws among entries other than uppercase `N`. Before normalization it could select `-`. Mutation-rate scaling compares every non-`N` pair at third positions in coding mode and every non-`N` pair in noncoding mode, before checking which columns are usable for SNPs. Before normalization, base–gap pairs could become mismatches and gap–gap pairs could become matches. In the outgroup-only fixture, the gap locus had seven times the mutation scalar of the clean control in both modes and population configurations, even though its masked position was excluded from SNP analysis. With `N` the corresponding ratios were `12/11` in coding and `36/35` in noncoding because the missing comparisons were skipped. These changes enter the mutation and recombination vectors and the scaling normalized across loci. [One-population consensus and scaling](../../bin/fasta2ABC_1pop.py#L186) · [Two-population consensus and scaling](../../bin/fasta2ABC_2pops.py#L209)

RNAseqFGT uppercases input, converts `-` to `N` and counts nucleotide alleles from A/C/G/T only. It can count a SNP supported by two real alleles when other copies are missing, while DILS's preprocessing excludes a site containing an ingroup `N`. The bundled executable produced byte-identical TSV output for the paired synthetic inputs. [RNAseqFGT reader](../../RNAseqFGT_src/RNAseqFGT_seq_reading.c#L194) · [RNAseqFGT SNP scan](../../RNAseqFGT_src/RNAseqFGT_analysis.c#L25)

**Correction.** Both preprocessors normalize parsed sequence characters with `.replace("-", "N")` before sequence filtering and ingroup/outgroup handling. Original FASTA files and alignment coordinates are preserved. [One-population parsing](../../bin/fasta2ABC_1pop.py#L121) · [Two-population parsing](../../bin/fasta2ABC_2pops.py#L130)

With a fixed sampling seed and hash seed, the paired inputs now give byte-identical retained-locus files, locus metadata, mutation and recombination vectors, and binary allele alignments across all eight configurations. The ingroup threshold locus is removed in every configuration, and the outgroup threshold locus is removed when an outgroup is requested. Locus-level statistics and SFS match for every retained locus. Full-fixture global and SFS outputs matched in the four configurations without an outgroup. The full outgroup fixtures originally hit the calculator timeout under both encodings. After BUG-017 was fixed, the complete fixtures matched in all eight configurations, including the global and SFS outputs. Separate before-and-after checks verified unchanged preprocessing outputs for gap-free N-only and A/C/G/T fixtures across all eight configurations. All 19 automated tests passed in the locked environment. [Regression](../../tests/test_fasta_missing_data.py) · [BUG-017](#bug-017--negative-roundoff-can-stall-the-observed-summary-calculator)

## BUG-013 · Alignment-end trimming before region selection

**Status** · Fixed. Terminal trimming is specific to coding alignments.

Both preprocessors previously removed the final three bases and truncated to a multiple of three for both regions. The developer approved retaining that precaution in coding mode even when the last triplet is a sense codon. Noncoding mode now passes the full alignment length to site filters, outgroup consensus and divergence calculations, coordinate normalization and effective length calculation. No stop codon detection was introduced. [One-population preprocessor](../../bin/fasta2ABC_1pop.py#L159) · [Two-population preprocessor](../../bin/fasta2ABC_2pops.py#L168) · [User manual](../user_manual.md#6-filtering-options)

| Fixture | Raw length | Old length before filtering | Corrected length before filtering | Corrected effective length with / without outgroup |
|---|---:|---:|---:|---|
| Coding terminal stop | 41 | 36 | 36 | 12 / 12 |
| Coding terminal sense | 41 | 36 | 36 | 12 / 12 |
| Noncoding anchor | 12 | 9 | 12 | 12 / 12 |
| Noncoding tail, terminal N and outgroup-only substitution | 14 | 9 | 14 | 12 / 13 |
| Noncoding edge, terminal N | 12 | 9 | 12 | 11 / 11, rejected at `Lmin=12` |

At `Lmin=12`, the corrected noncoding fixture retains the anchor and tail, each with a terminal SNP. The regression checks SFS, nucleotide diversity and cross-population divergence, coordinate normalization, mutation scalars normalized over the retained prefilter alignments and mutation and recombination vectors in `bpfile`. The two-population rates use the effective site count after masking. With the old trim and an outgroup, this fixture had no divergence left and the unchanged scalar routine stopped on division by zero. The comparison used `Lmin=6` to expose the old lengths without an outgroup. The separate coding comparison against `593fd74` found byte-identical preprocessing outputs for both stop and sense fixtures across all four coding configurations. Summary regressions use bounded per-locus calculations to avoid BUG-017. All 20 automated tests passed in the locked environment. [Length regression](../../tests/test_alignment_length.py) · [BUG-017](#bug-017--negative-roundoff-can-stall-the-observed-summary-calculator)

## BUG-014 · One-population coding workflow writes equal mutation and recombination rates

**Status** · Fixed, regression passed.

D2 recorded both `bpfile` vectors as `2.763e-8` with `rho_over_theta: 0.5`. In the one-population coding branch without an outgroup, line 382 now writes `bpfile_L5.append(mu*rho_over_theta)` in place of `bpfile_L5.append(mu)`. The other seven branches already applied the ratio. [One-population preprocessor](../../bin/fasta2ABC_1pop.py#L382) · [Two-population preprocessor](../../bin/fasta2ABC_2pops.py)

The two-locus regression checks all eight preprocessing branches at ratios 0, 0.5, 1 and 2. At `mu = 2.763e-8`, the corrected branch writes recombination rates of 0, `1.3815e-8`, `2.763e-8` and `5.526e-8` per base per generation. Before the fix, the regression detected mismatches at ratios 0, 0.5 and 2. After the fix, all 14 automated tests passed in the locked environment. [Rate regression](../../tests/test_bpfile_rates.py)

The one-population prior generator scales the per-base rates by `4 × N × L` for the tested constant-size model. Both two-population prior generators pass through the rates already scaled by `4 × Nref × nSites`. With an outgroup, the preprocessors apply the same locus-specific divergence scalar to both rates. A separate fixed-posterior check confirmed that the one-population predictive generator consumes the corrected rates. [One-population prior generator](../../bin/priorgen_1pop.py) · [Two-population prior generator](../../bin/priorgen_2pop.py) · [Population-growth prior generator](../../bin/priorgen_2pop_popGrowth.py) · [One-population predictive generator](../../bin/priorgen_gof_1pop.py)

## BUG-015 · Posterior adjustment and predictive sampling

**Status** · Accepted statistical behavior. Closed as not a bug.

The initial `Expansion_2N` training draws had `Npast <= N`, yet the adjusted posterior included `Npast > N`. Both posterior-predictive simulation stages used some of these reversed-size draws under the expansion label. The first `AM_1M_2N` posterior included `Tam > Tsplit` even though the initial reference draws order those times. The joint predictive sampler clips offending values to equality. Preserve all posterior adjustment and predictive sampling algorithms. No corrective action. [One-population predictive sampler](../../bin/priorgen_gof_1pop.py) · [Two-population predictive sampler](../../bin/priorgen_gof_2pop.py)

## BUG-016 · Sampling scope of nMin

**Status** · Audited and consistent with the approved chromosome-copy sampling convention. Documentation corrected.

Both preprocessors use a FASTA sequence record as the sampling unit. They read the locus and population fields in the header and carry the full ID alongside the sequence. The individual and allele fields do not control the draw. Each eligible locus receives its own `random.sample(range(eligible_count), nMin)` call for each focal population. The calls draw without replacement. More than `nMin` eligible copies are subsampled, exactly `nMin` copies are all used in sampled order, and fewer copies in any focal population exclude the locus. Odd counts are accepted and either allele of a diploid individual can be sampled alone. Population B uses a separate draw from its own pool. No common set of individuals is imposed across loci. [One-population sampling](../../bin/fasta2ABC_1pop.py#L151) · [Two-population sampling](../../bin/fasta2ABC_2pops.py#L160)

The order is FASTA parsing, gap-to-`N` normalization, per-sequence eligibility using the fraction of `N` over the full input length, locus eligibility by focal population counts and requested outgroup presence, alignment-length preparation for the selected region, and sampling of focal copies. Outgroup consensus and mutation-rate scaling follow sampling when an outgroup is used. Site or codon filtering and the effective-length check against `Lmin` determine final locus retention. A locus can therefore be sampled and still fail `Lmin`. Outgroup sequences pass the same sequence-level filter. The presence check requires at least one eligible outgroup copy and all eligible outgroup copies feed the per-position consensus. There is no outgroup `nMin` draw. [One-population parsing](../../bin/fasta2ABC_1pop.py#L119) · [Two-population consensus](../../bin/fasta2ABC_2pops.py#L211)

The preprocessors do not explicitly seed Python's `random` module, and the active workflow exposes no sampling seed option. Sampling and outgroup consensus share the interpreter's random state. Draws depend on the input record order, runtime and earlier draws. The regression seeds the interpreter externally and fixes `PYTHONHASHSEED` to stabilize output comparison. All eight population, region and outgroup configurations were checked with `nMin=3` and `nMin=4`. The fixtures cover counts above, at and below the threshold, distinct candidate pools, split allele pairs, separate A/B draws, outgroup presence and final `Lmin` rejection. Under the same runtime and input, the same external seed reproduced the sampled IDs, consensus and preprocessing outputs. A different seed changed the sampled IDs. All 22 automated tests passed in the locked environment.

The previous manual described a minimum number of sequences but left the sampling unit, scope and outgroup treatment implicit. The updated manual makes these explicit. Internal source comments still say “individuals” in places. Sampling code, seed behavior and FASTA naming were preserved. Downstream haploid/diploid compatibility is outside this audit. [Manual](../user_manual.md#6-filtering-options) · [Sampling regression](../../tests/test_nmin_sampling.py)

## BUG-017 · Negative roundoff can stall the observed summary calculator

**Status** · Fixed in all four active summary calculators.

Nine copies of the original D4f Tajima's D value `-0.9330205286959048` give `mean(x²) - mean(x)² = -1.1102230246251565e-16` with the old arithmetic. Bounded reproduction hung in the two observed calculators and the one-population simulator. The two-population simulator took the absolute value and returned a spurious SD of about `1.05e-8`. Pearson denominators used a similar cancellation-prone difference.

All four calculators now use centered sums of squares and products for SD and Pearson correlation. The population SD divisor and existing short-vector and zero-sum conventions are preserved. The square-root function rejects negative or nonfinite inputs explicitly and uses the standard square root. The numerical regression checks constant, nearly constant and variable vectors. The complete D4f fixture passed across all eight configurations for both encodings, including global statistics and SFS for all outgroup cases. Its per-locus and subset workaround was removed. [Numerical regression](../../tests/test_summary_variance.py) · [Full fixture](../../tests/test_fasta_missing_data.py)

## METH-001 · Use of Tajima's D in inference

**Status** · Audited and implemented in D4c-bis.

The original two-population hierarchy omitted columns 24–27 through its positional list. The shared selection now includes `DtajA_avg`, `DtajA_std`, `DtajB_avg` and `DtajB_std` before existing variance filters at every comparison, independently of `useSFS`. On preserved D2 tables, the four columns survived every comparison, with identical training and observation predictor order. Predictor counts changed from 26 to 30 with SFS disabled and from 53 to 57 with SFS enabled. The regression passed both flag settings on all three hierarchical paths, and all 15 automated tests passed in the locked environment. [Summary statistics audit](SUMMARY_STATISTICS_AUDIT.md) · [Regression](../../tests/test_model_comparison_sfs.py)

## PERF-001 · Fixed 30-second waits in the active workflows

**Status** · Fixed in the two-population DAG.

| Rules with waits removed | Synchronization |
| --- | --- |
| `fasta2ABC_2pops` | Preprocessing, the summary pipeline, and the YAML copy run in the foreground. The FASTA and source YAML are declared inputs, and the observed outputs are checked before dependent rules run. |
| `simulation_best_model` through `simulation_best_model_5`, `simulation_gof`, `simulation_gof_2`, and `simulation_locus_modelComp` | The Python launchers call blocking `os.system` with foreground commands and pipelines, including both population-growth configurations. The locus-specific isolation path creates its marker files synchronously. Added DAG declarations cover the `bpfile`, prior and SFS files, observed tables, and earlier batches actually read by the consumers. |
| `PCA_SS` | Foreground `Rscript` writes the three declared tables. Its input, `distribution_PCA.txt`, now depends explicitly on the prior, first-GOF and second-GOF batches read by the distribution generator. |
| `targets` | Foreground `tar` completes before cleanup. The archive is now a declared output. There is no notification command in this rule. Historical mail calls accompanied some waits, but Git does not establish the purpose of each delay. |

Both legacy cluster CLI launchers and the legacy web launcher pass `--latency-wait 10`. The README's direct CLI commands and Streamlit's Snakemake command inside a single Slurm allocation use the locked Snakemake default of five seconds. Snakemake waits when a declared output is missing after job exit. Shared-filesystem deployments can override the standard option in a direct invocation or through the configured Streamlit Snakemake wrapper. Validation used local scratch and did not measure cross-node visibility. [Cluster deployment](../cluster_deployment.md#8-slurm-submission-behavior) · [Historical execution budget](END_TO_END_VALIDATION.md#light-mode-workload-and-execution-budget)

Before-and-after dry runs kept the same rule counts in light mode (184 jobs) and standard mode (874 jobs). Fixed waits fell from 104 to zero in light mode and from 724 to zero in standard mode, saving 52 minutes and 6 hours 2 minutes of aggregate job-slot occupancy, respectively. The one-population Snakefile is byte-identical. Targeted runs checked observed preprocessing into RNAseqFGT, one one-locus posterior batch with 1,000 rows per table, GOF into PCA using preserved D2 batch tables, and the final archive with all 25 expected members and cleanup in a disposable copy. Removing a first-GOF spectrum stops the PCA target at DAG construction with the missing file identified. All 27 automated tests passed in the locked environment. [Two-population workflow](../../bin/Snakefile_2pop) · [Dependency regression](../../tests/test_example_configs.py) · [Observed regression](../../tests/test_observed_statistics.py)
