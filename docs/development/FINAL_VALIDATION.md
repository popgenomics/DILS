# DILS D5a · Final integration validation

Both light-mode CLI workflows **passed** with the locked Linux x86-64 `dils` environment and the production Snakefiles at `85b4243`. The integrity, content and Streamlit parser checks used the completed Slurm outputs. This is an integration check on two 24-locus fixtures. [D2 baseline](END_TO_END_VALIDATION.md)

| Dataset | Slurm job | Resources per Slurm allocation | Wrapper exit / elapsed | Inference steps | Archive |
| --- | ---: | --- | --- | ---: | --- |
| Darling | 61 | 2 CPUs, 8 GiB | 0 / 255 s | 258/258 | 26 members, PASS |
| Darling and Lighthouse | 62 | 8 CPUs, 24 GiB | 0 / 1,160 s | 183/183 | 25 members, PASS |

Evidence is in the external `d5/one` and `d5/two` directories. Each contains the original FASTA copy, run YAML, job logs, timing files, wrapper status, preserved `d5run` tree and final archive. Each archive rule completed and removed the active result tree after the intermediate copy was made. Both trailers passed gzip validation. Every tar member was a regular file, appeared exactly once, matched the stock archive list and matched the preserved file byte for byte. The two-population stock archive omits the generated plots and retains them in the intermediate tree. The one-population archive includes the SFS plot.

## Observed preprocessing and simulation tables

The FASTA copies are byte-identical to D2. YAML differed only in input path, configuration path and run name. The datasets retained the same 24 loci in the same order, with exactly six chromosome copies per focal population per locus. All locus metadata, printed global observed statistics, folded spectra and RNAseqFGT tables matched D2 byte for byte. The one-population locus table differed only by the expected removal of the final empty field (BUG-011). The two-population locus table was byte-identical. The observed ms-format blocks had identical SNP positions and haplotypes after allowing within-population row permutations and per-site swaps of the binary allele labels. Without an outgroup those labels depend on the sampled sequence order.

| D5 check | Darling | Darling and Lighthouse |
| --- | --- | --- |
| Integer effective lengths in `bpfile`, range and sum | 119–794, sum 7,049 | 106–711, sum 6,164 |
| Observed global statistics, locus statistics, SFS | 1 × 9, 24 × 5, 1 × 6 | 1 × 48, 24 × 24, 1 × 49 |
| Observed SFS total | 475 | 1,223 |
| `bpfile` mutation vector | Per-base `2.763e-8` everywhere | Per-locus `4 × 250000 × 2.763e-8 × Lsyno`, range 2.91036–19.634185 |
| `bpfile` recombination vector | Per-base `1.3815e-8` everywhere | `0.5 × theta`, range 1.45518–9.817093 |

The one-population recombination vector is exactly half its D2 value, as intended by BUG-014. The two-population vectors match D2 and use fractional `Lsyno` before rounding the simulator length upward. The gap, noncoding-length and empty-locus corrections had no effect on these retained coding alignments. The stable variance implementation produced no difference at the observed tables' output precision. [Bug registry](BUG_REGISTRY.md)

All ordinary batches had 1,000 finite, aligned statistic, SFS and prior rows, with dataset indices 0–999. Statistic and SFS headers matched the corresponding observed tables. Per-replicate SFS totals matched the mean segregating-site count times 24 within output rounding.

| Multilocus reference rows | Darling | Darling and Lighthouse |
| --- | ---: | ---: |
| Model comparison | 60,000 (6 models) | 70,000 (14 models) |
| Estimation and refinement | 175,000 (7 × 25,000) | 80,000 (20,000 / 10,000 / 20,000 / 10,000 / 20,000) |
| Posterior predictive | 10,000 (2 × 5,000) | 20,000 (2 × 10,000) |
| **Total, D2 and D5** | **245,000** | **170,000** |

## Inference, posterior predictive checks and viewer

Model reports contained confusion matrices, 250 votes per executed comparison and finite posterior model probabilities. D5 selected `Constant_2N` for Darling, compared with `Expansion_2N` in D2. The root probability was 0.6170 for Constant in D5 and 0.6177 for Expansion in D2. The heterogeneous-size probabilities on those distinct branches were 0.6519 and 0.9917. For Darling/Lighthouse both runs selected `AM_1M_2N` along isolation → AM → heterogeneous size. The four probabilities in order were 0.9128 / 0.6925 / 0.7231 / 0.4285 in D2 and 0.9127 / 0.6387 / 0.6483 / 0.4702 in D5. D5's within-AM votes were 65 / 78 / 36 / 71 in report order, with per-class errors of 0.5122–0.5442. The label “isolation” at the first split means absence of ongoing migration and includes ancient migration.

All estimation rounds returned their requested posterior rows (1,000 / 500 / 1,000 / 500 / 1,000 / 500 / 1,000 and 250 / 250 / 1,000 / 250 / 1,000), finite values and 10,000-row prior exports. Reported neural-network quantiles matched the saved draws in all rounds. The two-population RF report values matched the separate RF summaries after scaling, within output precision. Final neural-network medians and RF expectations below are on the report scale.

| Fixture | Parameter | D2 neural-network median → D5 | D2 RF expectation → D5 |
| --- | --- | ---: | ---: |
| Darling | `N` | 406,059 → 296,978 | 396,102 → 306,404 |
| | `shape_N_a` | 2.712 → 3.799 | 2.755 → 3.506 |
| | `shape_N_b` | 3.446 → 3.282 | 3.634 → 3.531 |
| | `Npast`, `Tdem` | 226,648 and 390,428 → absent | 229,842 and 378,959 → absent |
| Darling/Lighthouse | `N1` | 247,190 → 243,065 | 244,447 → 259,387 |
| | `N2` | 359,623 → 371,862 | 364,676 → 370,969 |
| | `Na` | 489,295 → 455,397 | 497,579 → 446,609 |
| | `shape_N_a` | 3.375 → 2.248 | 3.398 → 2.296 |
| | `shape_N_b` | 2.138 → 1.002 | 2.146 → 0.977 |
| | `Tsplit` | 955,142 → 1,328,561 | 970,617 → 1,335,238 |
| | `Tam` | 722,479 → 756,610 | 732,604 → 783,042 |
| | `M12` | 20.447 → 20.696 | 20.830 → 21.173 |
| | `M21` | 17.388 → 26.096 | 17.746 → 25.910 |

The constant model has no past size or size-change time. Two-population posterior differences persist under the same model, notably in `Tsplit` and `M21`. In D5, neither the first nor final two-population posterior contained `Tam > Tsplit`, and neither predictive stage had tied or reversed event times. D2 had 33 of 250 first-round reversals and 1,336 ties in the first predictive stage. Posterior adjustment and predictive sampling were preserved under BUG-015. Fresh simulation and forest randomness, corrected one-population recombination rates and the revised model-comparison predictors and LDA are possible contributors to the inference differences. The runs do not isolate their individual effects. [Variance and LDA audit](VARIANCE_LDA_AUDIT.md) · [Predictor audit](SUMMARY_STATISTICS_AUDIT.md)

Both GOF stages reproduced their reported predictive means, SFS medians and FDR-adjusted probabilities from the saved simulation tables. For Darling no statistic fell below 0.05 in either stage of either run. For Darling/Lighthouse the counts below 0.05 changed from 4/4 to 3/3. In D5, `DtajB_std`, `ss_sf` and `noSs_sf` fell below 0.05 in both rounds. The final `ss_sf` value of zero is the saved empirical tail estimate. These are measurable mismatches between the observed data and model predictions, even though the workflow and GOF calculation passed.

Each PCA contained 6,001 coordinate rows, with 2,000 each from the prior, first and optimized posterior simulations and one observation. Contributions and eigenvalues were finite. The first three axes explained 90.31% → 89.28% (Darling) and 56.80% → 56.25% (Darling/Lighthouse). The two-population locus report matched D2 byte for byte. All 24 rows used the expected isolation shortcut for AM, with probability 1 and two empty simulator placeholders. This run does not exercise a fitted migration locus classifier or heterogeneous-migration monolocus simulation. The one-population workflow has no locus classifier.

Streamlit's `load_archive` and `parse_archive` loaded both archives, including the observed tables, both posteriors, both GOF stages and PCA coordinates. Darling had 12 parsed parameter-report rows across the two methods and two stages. Darling/Lighthouse loaded its 24 locus-classification rows, the nine-row RF summary and `Nref = 250000`. This was a parser check on the finished archives. [Results parser](../../streamlit/results/parsers.py)

## Logs and timing

Both wrappers ended in `phase=complete` with exit 0. Slurm output recorded the specified CPU and memory values. The one-population launch briefly waited on Micromamba's process lock. R logged LDA collinearity in both workflows, confusion-matrix column-name append warnings, and one-population ggplot2 line-size deprecations. The two-population simulation launcher also emitted existing `mkdir` messages for directories already created by Snakemake. All affected jobs finished and the numerical and table checks passed.

| Equivalent timed scope | D2 | D5 |
| --- | ---: | ---: |
| Darling archive-only rule | 1.67 s | 1.46 s |
| Darling/Lighthouse archive-only rule | 30.90 s | 1.47 s |

The two-population archive reduction agrees with removal of its fixed 30-second delay. D5 inference took 254.40 s and 1,158.89 s. The D2 Darling timer covered 254 jobs after preparatory targets, compared with 258 from scratch in D5. D2's 1,563.31 s two-population timer covered the 110-job resume at eight CPUs, after an earlier two-CPU phase. Neither D2 inference timer covers the same workload as D5, so no inference speedup is calculated. [D2 timing](END_TO_END_VALIDATION.md) · [PERF-001](BUG_REGISTRY.md#perf-001--fixed-30-second-waits-in-the-active-workflows)

## Regression scope

Of 27 automated tests, 25 were rerun in the locked environment and passed. The native batch-generation and heterogeneous-migration monolocus simulation tests were excluded from the D5a-bis rerun to honor the instruction against new simulations. Both passed in the full D4l suite on the same `85b4243` code. No demographic workflow was rerun during inspection. These fixtures provide integration coverage for coding, no-outgroup light-mode runs and do not establish model recovery or parameter calibration. D4i remains deferred.
