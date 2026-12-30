#' Condense \link[GenomicRanges]{GRanges}
#' 
#' Condense a \link[GenomicRanges]{GRanges} object
#' by taking the min/max position per chromosome.
#' This helps to reduce the total number of queries, 
#' which can cause memory allocation problems 
#' due to repeated calls to the underlying C libraries. 
#' @param gr A \link[GenomicRanges]{GRanges} object.  
#' @param split_chromosomes Split into a named list by chromosome. 
#' 
#' @returns \link[GenomicRanges]{GRanges}
#' 
#' @export
#' @importFrom GenomicRanges GRanges seqnames start end GRangesList
#' @examples
#' gr <- unlist(
#'     GenomicRanges::GRangesList(
#'         "gr1"=GenomicRanges::GRanges("4:1-100"),
#'         "gr2"=GenomicRanges::GRanges("4:300-500"),
#'         "gr3"=GenomicRanges::GRanges("8:40-10000"))
#' )
#' gr2 <- condense_granges(gr = gr)                
condense_granges <- function(gr,
                             split_chromosomes = FALSE){ 
    grlist <- split_chromosomes_run(query_granges = gr)
    # Compressed range lists compute one minimum and maximum per sequence.
    # Parse all bounds at once to preserve the original strand and metadata
    # handling without constructing a separate GRanges for each chromosome.
    bounds <- paste0(
        names(grlist), ":",
        min(GenomicRanges::start(grlist)), "-",
        max(GenomicRanges::end(grlist)),
        recycle0 = TRUE
    )
    grc <- GenomicRanges::GRanges(bounds)
    if (!isFALSE(split_chromosomes)) {
        grc <- GenomicRanges::split(grc, seq_along(grc))
    }
    names(grc) <- names(grlist)
    return(grc)
}
