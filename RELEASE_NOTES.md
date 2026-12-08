# DILS 2026 maintenance release

Proposed version `v2026.1`.

## Installation and execution

- One Micromamba environment supplies Python, R, Streamlit and Snakemake. The
  Linux x86-64 explicit lock records package builds and checksums. PyPy,
  compatible native helpers and host shell utilities remain external runtime
  requirements. Slurm is required for application submission.
- The supported entry points are the direct Snakemake CLI and Streamlit.
  The installation guide describes both, includes C build commands and
  documents the automated regression suite. The historical Results example
  retains its analysis tables with portable metadata.
- Streamlit checks `sacct` first and uses `scontrol` when accounting cannot
  supply a state. It preserves reliably observed terminal states and offers
  available archives independently of monitoring.
- The two-population workflow declares intermediate file dependencies and
  the final archive. It removes 104 fixed 30-second waits in light mode and
  724 in standard mode. These counts correspond to 52 minutes and 6 hours
  2 minutes of aggregate occupied job slots. Elapsed savings depend on
  scheduling. Shared filesystems use Snakemake's output-visibility wait.

## Scientific bug fixes

- `useSFS` controls the SFS predictors at every two-population hierarchical
  comparison. Parameter estimation already applied this option and keeps
  its existing predictor selection.
- One-population coding loci without an outgroup use
  `mu × rho_over_theta` in the recombination vector.
- FASTA gaps are normalized to `N` before sequence eligibility and site
  filtering in both preprocessors, including outgroup records. Noncoding
  loci use the entire alignment before site filtering. Coding sequences keep
  the terminal-triplet precaution and codon-length truncation.
- Calculating interlocus SD and Pearson correlation with centered sums avoids
  cancellation. Existing statistical definitions and zero conventions are
  retained. Invalid square-root inputs now raise an error.
- The migration and isolation training pipelines for fitted monolocus
  classification request one native replicate per parameter line. The
  requested count no longer multiplies independent monolocus draws by the
  observed locus count.
- An empty retained-locus set produces an explanatory preprocessing error.
  RNAseqFGT wrapper failures propagate, and new one-population locus tables
  contain exactly their five named fields.

## Predictor policy and sampling

- The interlocus mean and SD of Tajima's D for each population are eligible
  at every two-population hierarchical comparison, with or without SFS.
  The calculation of Tajima's D and its use in estimation retain their
  existing behavior.
- Model classifiers retain predictors with pooled variation for the random
  forest. LDA separately excludes numerically ineligible predictors, and
  projects both training and observed data with the same fit. A collinear
  fit may yield fewer axes. When no axis can be computed, classifiers
  report that and fit the forest with the retained original predictors.
- `nMin` counts chromosome copies. Existing sampling is independent by
  locus and focal population, without replacement. Pairing of diploid
  copies and a common set of individuals across loci are optional.

## Compatibility and reproducibility

Preserve the original DILS revision, raw FASTA, YAML, reference tables
and result archive when reproducing an earlier analysis. Corrected site
selection, recombination and predictor eligibility can change simulated
tables, selected models, estimates and fit summaries. For a comparison
under the maintenance methodology, generate observed and simulated inputs
together with this release. Historical archives remain viewable where their
schema is supported. Existing stochastic behavior means that the
package lock alone cannot reproduce exact inference results.

## Validation and limitations

Both final production workflows passed on the 24-locus Darling and
Darling/Lighthouse fixtures using coding input, no outgroup and light mode.
The saved tables, posterior summaries, GOF, PCA and archive parsing were
checked. These runs establish integration behavior for those settings.
They do not measure scientific calibration, model recovery or inference
accuracy. The two-population run used the AM isolation shortcut. Focused
regressions cover the heterogeneous migration path separately.

The release checkout passed both dry-run DAGs, a localhost Streamlit
startup and Results viewer check, and 25 automated tests that do not
generate demographic simulations. The two simulation-generating tests had
already passed on the same scientific code. Both native helpers rebuilt
from source. The rebuilt RNAseqFGT reproduced the bundled executable's
turtle output. The 473 locked package URLs and SHA-256 checksums matched
the installed package records and cached archives. An offline transaction
dry run resolved the explicit lock. The startup checks reused the locked
runtime. A fresh environment was not installed.

- The broader ploidy and phasing audit is deferred. FASTA subsampling and
  outgroup consensus are stochastic, with no preprocessing seed exposed
  through the run YAML. Simulations and inference have additional random
  components.
- RNAseqFGT pools eligible raw records by locus and labels the result with
  the first record's population. On bundled turtle data, the historical
  `Contig74` value is `0`; the current executable reports `NA` because
  the lone SNP pair fails its non-singleton condition. The historical
  fixture and diagnostic methodology are preserved.
- Without readable Slurm accounting, expired controller records can leave
  the status unknown. Archive availability provides independent evidence.
  Deployment and latency checks were local or single-node. Multinode
  shared-filesystem behavior has not been validated.

[Installation](docs/installation.md) · [Scientific predictor audit](docs/development/SUMMARY_STATISTICS_AUDIT.md) · [Final integration validation](docs/development/FINAL_VALIDATION.md)
