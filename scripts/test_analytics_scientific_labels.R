#!/usr/bin/env Rscript

suppressPackageStartupMessages({
    library(dplyr)
    library(stringr)
})

source(file.path("R", "utils.R"))
source(file.path("R", "server_analytics_domain.R"))

cache_env <- function() new.env(parent = emptyenv())
domain <- init_analytics_domain(
    analyticsPreparedCache_env = cache_env(),
    analyticsMetricMatrixCache_env = cache_env(),
    analyticsExonDistCache_env = cache_env(),
    analyticsScatterPrepCache_env = cache_env(),
    analyticsScatterRenderCache_env = cache_env(),
    analyticsRadarSceneCache_env = cache_env(),
    analyticsRadarRenderCache_env = cache_env(),
    analyticsCorrSceneCache_env = cache_env(),
    analyticsCorrRenderCache_env = cache_env()
)

italic_h <- unname(domain$scientific_italic_unicode("h"))
stopifnot(identical(italic_h, "\u210E"))
stopifnot(!identical(utf8ToInt(italic_h), 0x1D455L))

prepared <- data.frame(
    GC_Content_pct = 41.2,
    Gene_Length_bp = 12345,
    Exons = 7L,
    CDS_to_Tx_pct = 73.5,
    x_label_plain = "Drosophila melanogaster | TP53 | tx1",
    x_label_scatter = "TP53\nDrosophila melanogaster",
    x_label_organism = "Drosophila melanogaster",
    x_label = "TP53",
    gene_full = "TP53",
    organism_full = "Drosophila melanogaster",
    organism_icon = "/icons/DNA.ico",
    transcript_full = "tx1",
    stringsAsFactors = FALSE
)

scatter <- domain$get_cached_scatter_prepared_df(prepared)
stopifnot(nrow(scatter) == 1L)
stopifnot(identical(
    scatter$scatter_label_plotmath,
    'atop(bold("TP53"),italic("Drosophila melanogaster"))'
))
stopifnot(identical(scatter$scatter_label_compact, "TP53\nDrosophila melanogaster"))

# The gene envelope includes 67 bp outside HKT1;1's selected transcript.
lengths <- data.frame(
    Gene = c("HKT1;1", "control"),
    Gene_Length_bp = c(2690L, 2650L),
    Transcript_Length_bp = c(2623L, 2650L),
    Exonic_bp = c(2006L, 2000L)
)
for (mode in c("homo", "ortho")) {
    ascending <- domain$apply_analytics_order(lengths, mode, "intron_bp_asc")
    descending <- domain$apply_analytics_order(lengths, mode, "intron_bp_desc")
    stopifnot(identical(ascending$Gene, lengths$Gene),
              identical(ascending$.intron_bp, c(617, 650)),
              identical(descending$Gene, rev(lengths$Gene)))
}

cat("analytics-scientific-labels-ok\n")
