# D4j and D4j-bis · Predictor variance and LDA in model comparison

BUG-003 has two confirmed failure modes. The one-population hierarchy and two-population locus classifier can discard a perfect class separator through DILS's within-class variance filters. The two-population hierarchy can retain the same predictor and then stop in MASS before a forest is fitted. Collinearity warnings are separate. They describe a rank reduction in the LDA calculation, and the original predictors still reach the forest whenever LDA succeeds. This audit used commit `e6fd90a`, installed `abcrf 2.0`, `MASS 7.3-66` and `ranger 0.18.0`, synthetic reference tables and preserved D2 outputs.

## D4j · Original classifier selection

| Script and path | DILS variance rule before calling ABC-RF |
|---|---|
| One-population hierarchy, constant/expansion/contraction and then size heterogeneity within the selected family | Drop the dataset ID. Drop a column when pooled training SD is below `1e-4` or when SD is below `1e-4` in **any of the six individual candidate models**. Both stages reuse the first mask, including removals caused by models outside the selected family. The six training models are finer groups than the first forest's three classes. |
| Two-population hierarchy, all eight comparison sites | Start from the shared summary-column selection and optional SFS. Drop the ID and columns with training SD below `1e-5` on the pooled rows for each comparison. There is no within-class test. The sites are migration vs isolation, IM vs SC, migration heterogeneity and size heterogeneity on the migration path, AM vs SI and size heterogeneity on the isolation path, then one of the within-AM or within-SI comparisons. |
| Two-population locus classifier, ongoing heterogeneous migration | Drop the ID, explicit divergence exclusions, and all SD and Pearson fields. Drop a column if it has an NA in the combined observed-global and simulation input, or training SD below `1e-4` pooled or in either class. The classifier maps names from the surviving training inputs to the observed locus table. It assigns labels directly in the isolation and homogeneous-migration paths. There is no active one-population locus classifier. |

None of these scripts screened multivariate collinearity or explicitly passed the `lda` argument. The first two used their positional predictor masks on both the simulation and observation tables. [One-population model comparison](../../bin/model_comp_1pop_allModels.R#L109) · [Two-population model comparison](../../bin/model_comp_2pop_allModels.R#L131) · [Locus-specific classification](../../bin/model_comp_2pop_locus.R#L56)

## What the installed package does

The bodies of `getS3method("abcrf", "formula")`, `getS3method("predict", "abcrf")` and MASS's `lda.default` were inspected in the locked runtime.

1. With the default `lda=TRUE`, `abcrf.formula` invokes MASS on the input formula before fitting the classification forest. It has no LDA-specific predictor mask and does not catch MASS errors.
2. MASS centers each predictor by its class mean and computes one SD across all centered rows, using the ordinary sample SD denominator. If **any** of these SDs is below `tol=1e-4`, it stops the entire fit. The error says “constant within groups” even for positive SD below the tolerance. A column can be constant in just one class and pass this test if the other class contributes enough residual variation. This is different from both DILS's any-class test and the two-population hierarchy's pooled SD on uncentered values.
3. For columns passing that check, MASS scales the residuals and computes an SVD. Singular directions at or below the tolerance are omitted. If positive rank remains but is less than the number of columns, it warns about collinearity and continues. This removes directions, without selecting specific original predictor columns for removal. A zero residual rank or a zero between-class rank can separately stop LDA.
4. When LDA succeeds, `abcrf` appends the `LD*` scores to the original input data and sends all columns to `ranger`. At prediction it applies the stored LDA transformation to observed and training data for allocation and the local error forest. With `lda=FALSE`, neither fit uses LDA scores. An original column appearing in the forest's predictor list does not guarantee that it is selected for any split.

[ABC-RF manual](https://cran.r-project.org/web/packages/abcrf/refman/abcrf.html) · [MASS LDA reference](https://stat.ethz.ch/R-manual/R-devel/library/MASS/html/lda.html)

## Synthetic fits

Each table held 40 rows per class and two background predictors. Fits used 250 trees, one core and seed 2301. Predictions used 80 separately generated observations and the matching training table. An experiment at the first fitting boundary of each unmodified DILS classifier supplied these data through its table reader and logged the columns passed to the actual installed classifier. With a within-class-constant separator, the one-population and locus scripts sent only the two background predictors. The two-population hierarchy sent all three, and its default fit stopped. Changing only that audit fit to `lda=FALSE` reached prediction.

| Added predictor | Pooled SD / class-centered SD | DILS one-pop / two-pop / locus | Raw ABC-RF default and explicit `TRUE` | Raw ABC-RF `FALSE` |
|---|---:|---|---|---|
| Globally constant | 0 / 0 | Drop / drop / drop | Stops before the forest | Fits, constant column has zero importance |
| Exact class separator | 0.503 / 0 | Drop / keep / drop | Stops before the forest | 80/80 held-out allocations, zero OOB error |
| Nearly constant within both classes, separated means | 0.503 / 2.98e-5 | Drop / keep / drop | Stops before the forest | 80/80, zero OOB error |
| Small pooled SD, separated means | 2.92e-5 / 1.49e-5 | Drop / keep / drop | Stops before the forest | 80/80, 2.5% OOB error |
| Constant in one class, varying in the other | 0.505 / 0.0421 | Drop / keep / drop | Fits with all raw predictors and LD1, 80/80, zero OOB error | 80/80, zero OOB error |
| Exact or near duplicate of a background predictor | 1.214 / 1.191 | Keep / keep / keep | Collinearity warning, both raw columns and LD1 retained, 73/80, 45% OOB error | Both raw columns retained, 74/80, 48.75% OOB error |

The two background predictors alone gave 74/80 allocations and 48.75% OOB error with default LDA. The comparisons above demonstrate information loss and execution failure in the constructed cases. They do not measure an accuracy effect on DILS biological data. The collinearity warning alone predicted neither failure nor a consistent classification penalty.

The fixture formulas below reproduce the input tables. For held-out observations, use `set.seed(2302)` and replace `t` with `runif(80, -1, 1)` before evaluating the same expressions.

```r
g <- rep(0:1, each = 40)
t <- rep(seq(-1, 1, length.out = 40), 2)
weak <- t + 0.23 * g
noise <- cos(7 * t)
targets <- list(
  global = rep(4, 80), class = g, near = g + 5e-5 * t,
  small_global = (g + 0.5 * t) * 5e-5, one_class = g * (1 + t / 10),
  collinear = 2 * weak, near_collinear = 2 * weak + 1e-7 * noise
)
# Fit factor(g) as the response with weak, noise and one target at a time.
```

## Preserved D2 tables

Concatenated the existing reference batches by model, reapplied the DILS masks, and calculated the MASS within-class standardized residual rank. No D2 scientific jobs were rerun. The saved logs show collinearity warnings in both one-population comparisons and all four comparisons reached on the two-population isolation/AM path. Both workflows completed. D2 has no fitted heterogeneous-migration locus forest to inspect. [D2 validation report](END_TO_END_VALIDATION.md)

- **One population.** The 60,000-row reference table had three globally constant folded SFS bins, `fA0`, `fA4` and `fA5`. The per-model rule removed no additional columns on this dataset. The 11 retained predictors gave residual rank 10 in the first comparison and in each of the three possible second-stage subsets. The surviving SFS counts summed to `bialsites_avg × 24` within output rounding.
- **Two populations.** The 70,000-row reference table had 22 globally constant SFS cells. With D2's original selection and SFS enabled, 53 columns survived at every comparison site. Their residual rank was 49, except for 48 within SI. With the current inclusion of Tajima's D, counts were 57 and ranks 53 or 52, respectively. All eight sites had zero columns below the MASS centered-SD tolerance after filtering. The folded spectrum contained three exact complementary pairs, `fA0_fB6` and `fA6_fB0`, `fA1_fB5` and `fA5_fB1`, and `fA2_fB4` and `fA4_fB2`. Total SFS counts again reproduced `bialsites_avg × 24` within rounding. With SFS disabled under the current selection, 30 columns survived everywhere, and only within SI was rank deficient (29). The logs establish that the warnings on the path actually taken were nonfatal. They do not establish whether model allocations would be different under another predictor or LDA policy.

## D4j · Proposed correction

Keep LDA enabled. Separate the raw forest mask from the LDA input mask in the affected classifiers. Retain class-separating columns that pass the existing pooled forest threshold, and apply the MASS centered-SD check only when constructing LDA scores. Keep the existing package call for fits where all retained inputs are LDA-eligible. In the exceptional fit, compute the scores on the eligible subset, apply the same transformation to training and observation, and pass the scores with the full raw predictor set to ABC-RF with its internal LDA step bypassed. The synthetic prototype kept the exact separator and LD1 together and recovered 80/80 allocations with zero OOB error. A zero-rank or empty LDA subset would require a separately agreed fit-level policy. The globally small but separable case also shows that existing absolute pooled thresholds are scale-dependent. Changing those thresholds is a separate choice.

D4j changes documentation only. Predictor selection, variance thresholds, LDA settings, dependencies and inference code were preserved.


## D4j-bis · Implemented correction

All three classifiers use `prepare_model_comparison` to build matching training and observation tables for each forest. The helper drops predictors only when they are exactly constant across that fit's training rows, after the script's existing input selection and locus-specific exclusions. It has no pooled SD threshold. Predictors with pooled variation stay in the forest regardless of their within-class SD. The two-population summary selection still includes all four Tajima's D fields as candidates and gates SFS on `useSFS`.

The helper applies the MASS centered SD tolerance of `1e-4` only to LDA inputs. It uses the fitted formula model to project both training and observed data, appends the scores after the raw predictors, and gives those augmented tables to the existing `abcrf` and `predict.abcrf` calls. The explicit `lda=FALSE` argument prevents internal recomputation. The existing classification forest and local error forest, and their settings, still determine allocations, votes and posterior probabilities. A missing eligible LDA subset or a recognized zero-rank or equal-means LDA error produces an explicit diagnostic and a raw-predictor fit. Collinearity warnings remain visible, and unrelated errors propagate. If all forest inputs are constant, the helper reports that no variable predictors remain. [Shared helper](../../bin/model_comparison_lda.R) · [ABC-RF regression](../../tests/test_model_comparison_lda.py) · [Hierarchy regression](../../tests/test_model_comparison_sfs.py)

On the ordinary synthetic table, the external LDA train and observation scores were identical to the installed MASS scores. With identical seeds and 250-tree settings, internal and explicit LDA produced identical original-plus-LD predictor names, out-of-bag error, allocations, votes and posterior probabilities. The exact, near-constant, small pooled-scale and one-class-constant separators all stayed in the forest and classified **80/80** held-out rows. The first three were excluded from LDA only, with their LDA scores identical to those from the background columns. The one-class-constant predictor contributed to LDA because pooled centered variation exceeded tolerance. Both collinear cases retained the raw duplicate and an LD axis. The tests also exercised raw-only fallback for an empty LDA subset and numerically identical group means, and verified that mismatched column order and non-finite training inputs raise errors.

A seeded 40-tree check reused full preserved D2 reference batches. The one-population hierarchy selected Expansion with heterogeneous size, retaining 11 raw predictors and adding two axes at the root and one at the second comparison. The two-population hierarchy reached the isolation/AM path with both flags. All executed two-population fits had the four Tajima's D columns. They used 30 raw predictors with SFS off and 57 with it on, adding one axis to each binary fit and three within AM. The final allocations were AM_2M_2N with SFS off and AM_1M_2N with SFS on at this test seed and tree count. The check verified matched column order, 40 votes per hierarchical prediction and finite posterior probabilities in [0,1]. These are validation fits on stored data, with a different tree count from the original D2 analysis.

D2 exercised the locus classifier's isolation shortcut. Its preserved data contain no fitted heterogeneous-migration locus branch, so that branch was checked with 80 synthetic training rows and two observed-format rows. The informative separator stayed in the three-column raw forest set alongside one LD axis. The fit had zero OOB error and returned the expected isolation and migration allocations with posterior probabilities of 1 in the fixture. The remaining hierarchical paths are covered by the branch-forcing SFS regression, which checks feature selection and alignment at the classifier boundary.

All 23 automated tests passed in the locked environment. No parameter estimators, posterior adjustment, dependencies or scientific datasets were modified.
