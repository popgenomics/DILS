# DILS maintenance roadmap

## D0 · Baseline and initial audit

Record the upstream baseline, identify both supported entry points, inventory dependencies and fixtures, and track issues with reproducible checks. [Bug registry](BUG_REGISTRY.md)

## D1 · Reproducible installation and smoke checks

1. D1a establishes a shared Streamlit and CLI runtime with a portable environment specification, a Linux x86-64 lock, dependency smoke checks, and a local Results viewer check. [Installation guide](../installation.md)
2. D1b validates both DAGs, observed-statistics targets and the RNAseqFGT invocation using small real and synthetic inputs. It records the retained loci, independently checked statistics and the historical fixture discrepancy. [Observed-data validation](OBSERVED_DATA_VALIDATION.md)

## D2 · Complete CLI workflow validation

Run both CLI workflows with the locked runtime and small deterministic input subsets. Record simulation and reference-table counts, inspect inference and archive outputs, and preserve intermediate data outside the checkout. [End-to-end validation](END_TO_END_VALIDATION.md)

## D3 · Streamlit and Slurm validation

D3a exercises FASTA upload, YAML generation, host Slurm submission, status refresh, and results handling through localhost Streamlit using the locked environment. Record submission and accounting separately. Complete status and exit-code validation on a Slurm installation with readable accounting. [Local Streamlit and Slurm validation](STREAMLIT_SLURM_VALIDATION.md)

## D4 · Scientific regression and repairs

- Prepare minimal one- and two-population end-to-end fixtures with recorded configuration, accepted loci and expected outputs. Keep runs small and record versions, seeds where controllable, and tolerances for stochastic comparisons.
- Cover observed and simulated statistics, reference-table dimensions and row alignment, model choices, parameter summaries, GOF and the archive inventory.
- Verify the scientific reports independently and use a focused regression before changing the affected logic. Measure workflow latency before changing the fixed delays recorded in PERF-001.
- D4i, the ploidy and phasing audit, is deferred by the developer.
- D4j audited BUG-003 variance filtering and LDA. D4j-bis implemented separate forest and LDA predictor eligibility. [Variance and LDA audit](VARIANCE_LDA_AUDIT.md)

## D5 · Final validation and public maintenance release

D5a submitted fresh light-mode Slurm runs with the preserved D2 Darling and Darling/Lighthouse inputs. D5a-bis checked the completed outputs and both Results archives. Both workflows passed the integration checks. [Final validation](FINAL_VALIDATION.md)

Release preparation follows final integration validation. Update installation, user and scientific documentation in English. Validate the locked environment and the CLI and Streamlit entry points on a clean installation. Review the release branch from the upstream baseline so the published history contains portable code, dependency specifications, documentation, and tests. Record the scientific regressions and known limitations in the release notes.

## Later · Infusion parameter-estimation evaluation

Compare Infusion with the validated ABC-RF parameter estimator on matched fixtures. Measure parameter recovery, uncertainty and computational cost. The comparison is scoped to parameter estimation.
