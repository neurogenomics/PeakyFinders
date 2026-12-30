# PeakyFinders development

Keep chromosome query tests offline and deterministic. Include empty ranges,
strand mixtures, unused sequence levels, and both GRanges and GRangesList
outputs when changing query condensation.

With GenomicRanges and testthat installed, run the focused checks from the
repository root.

```sh
Rscript --vanilla -e 'source("R/split_chromosomes_run.R"); source("R/condense_granges.R"); testthat::test_file("tests/testthat/test-condense_granges.R", stop_on_failure=TRUE)'
```

The focused command checks these two source files. The package-wide
rworkflows checks on pull requests also exercise integration and packaging.

When changing pooled peak argument handling, run the argument forwarding
test separately from the MACSr integration test. Leave the latter enabled.
The forwarding test uses a local capture function and requires no files.

```sh
Rscript --vanilla -e 'source("R/check_groups.R"); source("R/messager.R"); source("R/pooled_peaks.R"); testthat::test_file("tests/testthat/test-pooled_options.R", stop_on_failure=TRUE)'
```
