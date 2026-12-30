test_that("condense_granges works", {

    # Create test GRanges with multiple ranges on same chromosome
    gr <- unlist(
        GenomicRanges::GRangesList(
            "gr1" = GenomicRanges::GRanges("chr4:1-100"),
            "gr2" = GenomicRanges::GRanges("chr4:300-500"),
            "gr3" = GenomicRanges::GRanges("chr8:40-10000")
        )
    )

    # Test basic condensing
    gr2 <- condense_granges(gr = gr)
    testthat::expect_true(methods::is(gr2, "GRanges"))
    # Should condense to 2 ranges (one per chromosome)
    testthat::expect_equal(length(gr2), 2)

    # Check chr4 was condensed to span 1-500
    chr4_range <- gr2[GenomicRanges::seqnames(gr2) == "chr4"]
    testthat::expect_equal(GenomicRanges::start(chr4_range), 1)
    testthat::expect_equal(GenomicRanges::end(chr4_range), 500)

    # Check chr8 range preserved
    chr8_range <- gr2[GenomicRanges::seqnames(gr2) == "chr8"]
    testthat::expect_equal(GenomicRanges::start(chr8_range), 40)
    testthat::expect_equal(GenomicRanges::end(chr8_range), 10000)

    # Test split_chromosomes option
    gr3 <- condense_granges(gr = gr, split_chromosomes = TRUE)
    testthat::expect_true(methods::is(gr3, "GRangesList"))
    testthat::expect_equal(length(gr3), 2)
})

test_that("chromosome bounds ignore strand and retain only used sequence levels", {
    gr <- GenomicRanges::GRanges(
        c("chr3:12-13:+", "chr1:22-23:-", "chr3:3-6:-", "chr1:22-23:-",
          "chr2:9-8", "unused:1-2"),
        score = 1:6
    )
    names(gr) <- paste0("row", seq_along(gr))
    # Present the first chromosome last to distinguish sequence-level order
    # from encounter order and alphabetic sorting.
    gr <- gr[c(2, 5, 3, 4, 1)]
    expected <- GenomicRanges::GRanges(c("chr3:3-13", "chr1:22-23", "chr2:9-8"))
    expected_list <- GenomicRanges::GRangesList(
        chr3 = expected[1], chr1 = expected[2], chr2 = expected[3]
    )
    names(expected) <- c("chr3", "chr1", "chr2")
    testthat::expect_identical(condense_granges(gr), expected)
    testthat::expect_identical(condense_granges(gr, TRUE), expected_list)
})

test_that("empty queries and single chromosomes preserve their return shapes", {
    gr <- GenomicRanges::GRanges("chr10:4-8:-")
    empty <- gr[0]
    empty_list <- GenomicRanges::GRangesList()
    names(empty_list) <- character()
    testthat::expect_identical(condense_granges(empty), unlist(empty_list))
    testthat::expect_identical(condense_granges(empty, TRUE), empty_list)
    expected <- GenomicRanges::GRangesList(chr10 = GenomicRanges::GRanges("chr10:4-8"))
    testthat::expect_identical(condense_granges(gr), unlist(expected))
    testthat::expect_identical(condense_granges(gr, TRUE), expected)
})
