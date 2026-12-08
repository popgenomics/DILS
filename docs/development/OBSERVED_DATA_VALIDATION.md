# DILS observed-data validation

D1b exercised both active Snakemake preprocessing and recombination rules in the locked runtime, with a two-core limit. The targets cover FASTA filtering, observed ms-format data, summary statistics and the bundled four-gamete test.

## Input datasets and filtering

The turtle fixture uses DILS headers of the form `locus|population|individual|allele`, with consecutive allele pairs and equal sequence lengths within each locus. All loci contain 20 sequences of `Emys_orbicularis`. The validation used the README example's `max_N_tolerated: 0.2`, `nMin: 6` and `Lmin: 100`, with `region: noncoding` and no outgroup. Two loci qualified. [Turtle FASTA](../../RNAseqFGT_src/test.fas) · [Input format](../user_manual.md#4-fasta-input-format)

| Locus | Raw length (bp) | Raw N bases across sequences | Raw polymorphic columns | Sequences passing the N filter | Outcome |
| --- | ---: | ---: | ---: | ---: | --- |
| Contig69 | 1320 | 9044 | 8 | 10 | Retained, with six sequences sampled |
| Contig74 | 1275 | 24574 | 2 | 0 | Rejected by the sequence-count filter |
| Contig75 | 903 | 17136 | 0 | 0 | Rejected by the sequence-count filter |
| Contig79 | 1740 | 17834 | 8 | 6 | Retained, with all six passing sequences used |
| Contig84 | 324 | 5530 | 0 | 0 | Rejected by the sequence-count filter |

Raw polymorphic columns contain at least two distinct A/C/G/T bases before filtering. The turtle and Mytilus inputs had zero gap characters. With more than six qualifying sequences, the preprocessor samples without a fixed seed, so Contig69 statistics can vary on rerun.

The Mytilus input was streamed from the archived FASTA. Records were grouped by consecutive locus ID. The extraction kept every Darling and Lighthouse record, in its original order, for the first 64 loci containing both population labels. It copied each original header and sequence verbatim. Each selected locus had six records per population, including records consisting mostly or entirely of `N`. The selection used population presence and archive order. It included 768 sequences of 300 to 4722 bp with 684,266 total `N` bases. [Mytilus archive](../../example/mytilus_renamed.tar.xz)

The first eight loci retained zero under the tutorial's coding configuration. Expanding to the first 64 with the same thresholds retained two. Of the 62 rejected loci, 57 had fewer than six qualifying sequences in a focal population. The other five passed the sequence-count filter but fell below 100 synonymous sites. [Darling/Lighthouse configuration](../../example/DarlingLighthouseSFS.yaml)

| Locus passing the sequence-count filter | Usable synonymous sites | Outcome |
| --- | ---: | --- |
| Contig10997__m_7995 | 76.777778 | Rejected by `Lmin` |
| Contig12927__m_9302 | 95.444444 | Rejected by `Lmin` |
| Contig132__m_86 | 710.611111 | Retained |
| Contig14079__m_10243 | 76.777778 | Rejected by `Lmin` |
| Contig14160__m_10309 | 660.722222 | Retained |
| Contig14549__m_10654 | 90.194444 | Rejected by `Lmin` |
| Contig14656__m_10760 | 51.555556 | Rejected by `Lmin` |

## Preprocessing and output checks

Both preprocessors take a FASTA path, run identifier, focal population name or names, outgroup name or `NA`, region mode, `Lmin`, `max_N_tolerated`, `nMin`, mutation rate, recombination-to-mutation ratio and helper directory. The two-population preprocessor also takes `Nref` between `nMin` and the mutation rate. They write `nLoci.txt`, a locus-info TSV, `bpfile` and an observed `.ms` file. The Snakemake rules pipe the observed `.ms` into their population-specific calculators with the run directory and an outgroup flag. The rules also write general information and the run configuration, plus `Nref.txt` for two populations. [One-population rule](../../bin/Snakefile_1pop) · [Two-population rule](../../bin/Snakefile_2pop)

The sequence filter counts uppercase `N` and subsamples each retained population to `nMin`. The current alignment setup subtracts three bases and truncates to a multiple of three before either region branch. Noncoding processing keeps columns with at most two alleles and no `N` in the sampled sequences. Coding processing uses valid codons with at most two codon states, sums their average synonymous-site contributions and emits synonymous polymorphisms. `bpfile` stores the ceiling of the usable length consumed by the statistics calculators. [One-population preprocessor](../../bin/fasta2ABC_1pop.py) · [Two-population preprocessor](../../bin/fasta2ABC_2pops.py)

| Dataset and locus | Raw / trimmed alignment length | Usable sites in `bpfile` | Sequences A / B | Observed segregating sites |
| --- | --- | ---: | --- | ---: |
| Turtle Contig69 | 1320 / 1317 | 1091 | 6 | 6 |
| Turtle Contig79 | 1740 / 1737 | 1374 | 6 | 7 |
| Mytilus Contig132__m_86 | 3747 / 3744 | 711 | 6 / 6 | 159 |
| Mytilus Contig14160__m_10309 | 3159 / 3156 | 661 | 6 / 6 | 50 |

The two retained locus IDs and their order matched across the info file, ms-format blocks and `ABCstat_loci.txt` for each run. Each `bpfile` vector had two entries. The turtle's noncoding vectors contain usable lengths, sample sizes, `mu` and `mu × rho_over_theta`. The Mytilus vectors contain lengths, sample sizes for A and B, and locus-scaled theta and rho. For this configuration theta is `4 × Nref × mu × unrounded usable length`, with `Nref = N_max / 2 = 250000`, and rho is theta times the configured ratio. Block lengths, position counts and haplotype widths matched the reported segregating sites and sample sizes. The Mytilus allele counts derived from the source codons matched the first six ms-format rows for Darling and the last six for Lighthouse, allowing a flip of the binary allele labels.

| Output | One-population data rows × named columns | Two-population data rows × named columns |
| --- | --- | --- |
| `ABCstat_global.txt` | 1 × 9 | 1 × 48 |
| `ABCstat_loci.txt` | 2 × 5 | 2 × 24 |
| `ABCjsfs.txt` | 1 × 6 | 1 × 49 |

The headers matched the field names and order declared by both calculators. The one-population locus rows have an extra trailing tab. Named numeric fields were finite in both runs. The no-outgroup SFS uses minor-allele counts. The joint SFS folds on the combined allele count, splitting a tie equally between mirror cells. The one-population spectrum had a total of 13 and the joint spectrum had a total of 209, equal to the respective sums of observed segregating sites. `useSFS` is a downstream setting. [One-population calculator](../../bin/mscalc_1pop_observedDataset_SFS.py) · [Two-population calculator](../../bin/mscalc_2pop_observedDataset_SFS.py)

## Independent numerical checks

The synthetic alignment uses six sequences per population and 120 usable sites. A shared 3:3 split gives 9 unlike pairs out of 15 within either population. A private singleton gives another 5 unlike pairs in A. A third site is fixed for opposite alleles in A and B. These counts give the reference values below. The tests allow a tolerance of `5e-6` for reported five-decimal statistics.

| Quantity | Expected value |
| --- | --- |
| Segregating sites, one / two populations | 2 / 3 |
| Nucleotide diversity in A | `14 / (15 × 120)`, approximately 0.00778 |
| Nucleotide diversity in B | `9 / (15 × 120)`, 0.00500 |
| Mean cross-population divergence | `(36 + 18 + 6) / (36 × 120)`, approximately 0.01389 |
| Folded one-population SFS | `fA1 = 1`, `fA3 = 1` |
| Folded joint SFS | `fA0_fB6 = 0.5`, `fA6_fB0 = 0.5`, `fA1_fB0 = 1`, `fA3_fB3 = 1` |

Direct counting on the six eligible Contig79 FASTA sequences gave seven biallelic positions and 44 unlike pairs across 1374 usable sites, yielding `piA = 0.00213489`. For Mytilus, counting differences directly in the raw sequences at the reported variable codons gave A/B/between-population unlike-pair counts of 140/415/3842 at `Contig132__m_86` and 33/74/1362 at `Contig14160__m_10309`. The resulting A and B nucleotide diversity and cross-population divergence agreed with the output to its reported precision. [Synthetic regression](../../tests/test_observed_statistics.py)

## RNAseqFGT and the shell correction

Both original active rules invoked a Bash arithmetic conditional through `sh`. With dash the conditional was parsed as a redirection from a file named `99990`. Both wrappers wrote a false long-line warning into the expected output paths, and Snakemake reported success. A full workflow could package that warning as its recombination result. With Bash, the original one-population wrapper also used the locus-name column as a number, both wrappers ended with an invalid top-level `return`, and a native failure could leave a partial table copied to the results path. The original `|| true` explicitly hid nonzero wrapper exits, including the Bash exit 2 reproduced with the valid fixture.

The corrected rules invoke Bash and propagate failures. The wrappers delegate FASTA and physical line-length validation to the bundled executable, preserve its diagnostics, reject empty output, and copy a result only after successful execution. A successful TSV can contain `NbRec=0` for a testable locus without a detected event, or `NbRec=NA` when the test cannot establish a recombination count. Bad FASTA such as an unpaired allele is a task failure. The regressions failed on the original code and passed after the correction. [Rule regression](../../tests/test_recombination.py)

The corrected outputs matched the executable byte for byte for five turtle loci and 64 Mytilus loci. Direct RNAseqFGT on the turtle fixture differed from the historical TSV in one cell. `Contig74` has `NbRec=NA` in the current output and `0` in the historical file. Its two biallelic positions are 1101 and 1221 (one-based). Their base counts are `N=18, G=1, T=1` and `N=16, C=3, T=1`. The only SNP pair fails the current non-singleton allele criterion, which explains the current `NA`. The corresponding coverage remains `0.2`. The first Git commit already contains the historical TSV, current bundled executable and C sources, so the provenance of the older value is unresolved. The historical TSV remains available for comparison. [FGT implementation](../../RNAseqFGT_src/RNAseqFGT_analysis.c) · [Historical TSV](../../RNAseqFGT_src/test.out)

## Reproduce the checks

From the checkout, run the three test files using the pinned environment. The five tests cover the two example DAGs and Streamlit YAML serialization, synthetic observed statistics through both workflows, native output parity and propagation of malformed or empty recombination inputs.

```bash
micromamba run -n dils python -B -m unittest discover -s tests -v
```

For either real fixture, set `timeStamp: observed` and replace `infile` and `config_yaml` with the absolute FASTA and run YAML paths. From the checkout, set `dils_work` to the external directory holding the input and configuration, and choose the matching Snakefile.

```bash
micromamba run -n dils snakemake observed/ABCstat_global.txt observed/results_recombination.txt \
  --snakefile "$PWD/bin/Snakefile_1pop" --directory "$dils_work" \
  --cores 2 --configfile "$dils_work/run.yaml"
```

The default two-population example now matches the two-population Streamlit schema. The two existing example configurations both built their respective DAGs in dry runs after substituting input and configuration paths. [Example configuration regression](../../tests/test_example_configs.py) · [Installation](../installation.md) · [Open findings](BUG_REGISTRY.md)
