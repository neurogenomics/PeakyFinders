test_that("pooled MACSr preserves defaults and explicit options", {
    # Inspect arguments at the backend boundary without touching a BAM.
    capture <- function(bam_files, outdir, g, verbose, ...) list(...)
    call <- pooled_peaks
    environment(call) <- list2env(
        list(pooled_peaks_macsr = capture, pooled_peaks_seacr = capture),
        parent = environment(call)
    )
    run <- function(...) call("test.bam", verbose = FALSE, ...)

    # MACSr::callpeak has cutoff_analysis, not cutoff. R partially matches
    # a supplied cutoff = NULL to that boolean parameter.
    testthat::expect_identical(run(), list())
    testthat::expect_identical(run(cutoff = NULL), list())
    testthat::expect_identical(
        run(cutoff_analysis = TRUE, qvalue = 0.02),
        list(cutoff_analysis = TRUE, qvalue = 0.02)
    )
    testthat::expect_identical(run(cutoff = 0.4), list(cutoff = 0.4))
    testthat::expect_identical(run(method = "SEACR"), list(control = NULL))
    testthat::expect_identical(
        run(method = "SEACR", cutoff = "control.bedgraph"),
        list(control = "control.bedgraph")
    )
})
