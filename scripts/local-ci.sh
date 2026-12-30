#!/usr/bin/env bash
# Offline source checks. The manual rworkflows matrix covers full integration.
set -euo pipefail
cd "$(dirname "$0")/.."
if command -v gitleaks >/dev/null 2>&1 && git rev-parse --git-dir >/dev/null 2>&1; then
    gitleaks git --pre-commit --staged --no-banner --redact
fi
for doc in vignettes/*.Rmd; do
    pandoc --from=markdown --to=json "$doc" --output=/dev/null
    echo "Parsed $doc"
done
Rscript --vanilla - <<'RS'
r_files <- list.files("R", pattern = "[.]R$", full.names = TRUE)
stopifnot(length(r_files) > 0L)
for (file in r_files) invisible(parse(file))
cat("Parsed", length(r_files), "R source files\n")
for (file in c("split_chromosomes_run", "condense_granges", "check_groups",
               "messager", "pooled_peaks")) {
    source(file.path("R", paste0(file, ".R")))
}
for (test in c("test-condense_granges.R", "test-pooled_options.R")) {
    testthat::test_file(file.path("tests", "testthat", test),
                        reporter = "summary", stop_on_failure = TRUE)
}
root <- getwd()
setwd(tempdir())
status <- system2(file.path(R.home("bin"), "R"),
                  c("CMD", "build", "--no-build-vignettes", "--no-manual",
                    "--no-resave-data", shQuote(root)))
stopifnot(status == 0L, length(Sys.glob("PeakyFinders_*.tar.gz")) == 1L)
RS
