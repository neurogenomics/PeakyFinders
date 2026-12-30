# PeakyFinders development

Keep chromosome query tests offline and deterministic. Include empty ranges,
strand mixtures, unused sequence levels, and both GRanges and GRangesList
outputs when changing query condensation.

With GenomicRanges and testthat installed, run the focused checks from the
repository root.

```sh
Rscript --vanilla -e 'source("R/split_chromosomes_run.R"); source("R/condense_granges.R"); testthat::test_file("tests/testthat/test-condense_granges.R", stop_on_failure=TRUE)'
```

Run `scripts/local-ci.sh` before submitting changes. Record the commit and
local result on the pull request. Keep the full rworkflows integration
checks on manual dispatch only. The offline source build omits vignette
rendering and manual generation, so use the full checks when requested.

When changing pooled peak argument handling, run the argument forwarding
test separately from the MACSr integration test. Leave the latter enabled.
The forwarding test uses a local capture function and requires no files.

```sh
Rscript --vanilla -e 'source("R/check_groups.R"); source("R/messager.R"); source("R/pooled_peaks.R"); testthat::test_file("tests/testthat/test-pooled_options.R", stop_on_failure=TRUE)'
```

## Linux package checks

The Linux job uses the Imperial College London mirror from the
[CRAN directory](https://cran.r-project.org/mirrors.html). The workflow
sets the CRAN option in the disposable container profile before rworkflows
appends its library path. The runner also checks the option in a fresh
R process. Keep all Bioconductor repositories and package checks enabled.

If downloads fail, check the effective mirror with
`Rscript -e 'print(BiocManager::repositories())'` in the runner. Compare the
reported source archive URLs with the failed requests. The RSPM environment
variable alone does not establish which mirror supplied the sources.
