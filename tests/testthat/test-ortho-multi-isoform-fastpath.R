library(testthat)
library(shiny)

resolve_project_file <- function(...) {
    direct <- file.path(...)
    if (file.exists(direct)) direct else file.path("..", "..", ...)
}

test_that("vectorized merge_feature_ranges matches iterative merge across edge cases", {
    srv_lines <- readLines(resolve_project_file("server.R"), warn = FALSE)
    start_ln <- grep("^\\s*unique_feature_ranges\\s*<-", srv_lines)[[1L]]
    end_ln <- grep("^\\s*feature_ranges_union_length\\s*<-", srv_lines)[[1L]] - 1L
    env <- new.env(parent = globalenv())
    eval(parse(text = srv_lines[start_ln:end_ln]), envir = env)

    merge_ref <- function(ranges_df) {
        out <- env$unique_feature_ranges(ranges_df)
        if (nrow(out) <= 1) return(out)
        merged <- data.frame(start = out$start[1], end = out$end[1], stringsAsFactors = FALSE)
        for (i in 2:nrow(out)) {
            if (out$start[i] <= merged$end[nrow(merged)] + 1) {
                merged$end[nrow(merged)] <- max(merged$end[nrow(merged)], out$end[i])
            } else {
                merged <- rbind(merged, data.frame(start = out$start[i], end = out$end[i], stringsAsFactors = FALSE))
            }
        }
        merged
    }

    cases <- list(
        data.frame(start = numeric(0), end = numeric(0)),
        data.frame(start = 100, end = 250),
        data.frame(start = c(10, 21, 50), end = c(20, 30, 60)),         # touching (20+1 == 21)
        data.frame(start = c(10, 15, 12, 100), end = c(50, 30, 60, 120)), # nested + overlapping
        data.frame(start = c(500, 10, 10, 200), end = c(400, 20, 20, 250)), # reversed + duplicates + unsorted
        data.frame(start = c(1, 5, 10, 15, 20), end = c(3, 8, 12, 18, 25)), # all disjoint
        data.frame(start = c(1, 2, 3, NA, 100), end = c(50, 10, 5, 20, 120)) # NA + nested inside wide span
    )

    for (df in cases) {
        expect_identical(env$merge_feature_ranges(df), merge_ref(df))
    }
})

test_that("select_ortho_representative_plot_ids pre-filters unique canonicals without parsing isoforms", {
    srv_lines <- readLines(resolve_project_file("server.R"), warn = FALSE)
    fn_start <- grep("^\\s*select_ortho_representative_plot_ids\\s*<-", srv_lines)[[1L]]
    fn_end <- grep("^\\s*alignedRepresentativePlotIdsOrthologous\\s*<-", srv_lines)[[1L]] - 1L

    env <- new.env(parent = globalenv())
    env$`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
    env$canonical_gene_group_key <- function(query_gene = "", matched_gene_name = "", matched_gene_id = "", title_gene = "") {
        tolower(trimws(matched_gene_name))
    }
    env$extract_title_field <- function(title, field) ""
    parse_calls <- 0L
    env$as_feature_ranges <- function(df) {
        parse_calls <<- parse_calls + 1L
        if (nrow(df) == 0L) return(data.frame(start = numeric(0), end = numeric(0)))
        data.frame(start = as.numeric(df$V4), end = as.numeric(df$V5))
    }
    env$unique_feature_ranges <- function(x) x
    env$feature_ranges_union_length <- function(x) if (nrow(x) == 0L) 0 else sum(x$end - x$start + 1)
    env$parse_gff_attributes <- function(x) list()
    env$pick_attr <- function(parsed, keys) ""
    env$compute_transcript_span <- function(fd) c(start = min(fd$V4), end = max(fd$V5))
    env$transcript_span_length <- function(sp) sp[["end"]] - sp[["start"]] + 1
    eval(parse(text = srv_lines[fn_start:fn_end]), envir = env)

    mk_fd <- function(cds_len) {
        data.frame(
            V2 = c("BestRefSeq", "BestRefSeq"),
            V3 = c("mRNA", "CDS"),
            V4 = c(1L, 1L),
            V5 = c(cds_len + 100L, cds_len),
            V9 = c("ID=tx", "Parent=tx"),
            stringsAsFactors = FALSE
        )
    }

    # Case 1: 1 canonical + 50 non-canonical isoforms + 1 canonical copy across 2 species
    ids <- as.character(c(1:51, "1_c", 52:55))
    files_map <- stats::setNames(lapply(seq_along(ids), function(i) mk_fd(1000L + i)), ids)
    titles_map <- stats::setNames(as.list(rep("Gene: BRCA1", length(ids))), ids)
    org_map <- stats::setNames(
        c(rep(list(list(name = "Homo sapiens")), 52L), rep(list(list(name = "Mus musculus")), 4L)),
        ids
    )
    ann_map <- stats::setNames(
        c(rep(list("human.gff"), 52L), rep(list("mouse.gff"), 4L)),
        ids
    )
    gene_meta_map <- stats::setNames(lapply(ids, function(pid) {
        list(
            display_gene_name = "BRCA1",
            is_canonical = pid %in% c("1", "52"),
            is_canonical_copy = identical(pid, "1_c")
        )
    }), ids)

    parse_calls <- 0L
    got <- env$select_ortho_representative_plot_ids(ids, titles_map, org_map, ann_map, files_map, gene_meta_map)
    expect_identical(got, c("1", "52"))
    # Unique canonical in each group -> zero heavy CDS/GFF parsing calls!
    expect_identical(parse_calls, 0L)

    # Case 2: Multiple canonicals tie-break + fallback group with zero canonicals
    ids2 <- c("10", "11", "20", "21")
    files_map2 <- list("10" = mk_fd(500L), "11" = mk_fd(1500L), "20" = mk_fd(300L), "21" = mk_fd(900L))
    titles_map2 <- stats::setNames(as.list(rep("Gene: TP53", 4L)), ids2)
    org_map2 <- list(
        "10" = list(name = "Homo sapiens"), "11" = list(name = "Homo sapiens"),
        "20" = list(name = "Mus musculus"), "21" = list(name = "Mus musculus")
    )
    ann_map2 <- list("10" = "h.gff", "11" = "h.gff", "20" = "m.gff", "21" = "m.gff")
    gene_meta_map2 <- list(
        "10" = list(display_gene_name = "TP53", is_canonical = TRUE, is_canonical_copy = FALSE),
        "11" = list(display_gene_name = "TP53", is_canonical = TRUE, is_canonical_copy = FALSE),
        "20" = list(display_gene_name = "TP53", is_canonical = FALSE, is_canonical_copy = FALSE),
        "21" = list(display_gene_name = "TP53", is_canonical = FALSE, is_canonical_copy = FALSE)
    )
    parse_calls <- 0L
    got2 <- env$select_ortho_representative_plot_ids(ids2, titles_map2, org_map2, ann_map2, files_map2, gene_meta_map2)
    expect_identical(got2, c("11", "21"))
    expect_identical(parse_calls, 4L)
})

test_that("orthologous hydrated isoform ids are cleaned on destroy and clear", {
    lifecycle_env <- new.env(parent = globalenv())
    lifecycle_env$`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
    sys.source(resolve_project_file("R", "server_plot_lifecycle_domain.R"), envir = lifecycle_env)

    rv <- function(val = list()) shiny::reactiveVal(val)
    ortho_hydrated <- rv(c("1_c", "2", "3"))
    mock_session <- shiny::MockShinySession$new()
    domain <- lifecycle_env$init_plot_lifecycle_domain(
        input = list(),
        output = new.env(parent = emptyenv()),
        session = mock_session,
        preferredSearchWorkflow_fn = function() "orthologous",
        preloadedRegistry_rv = rv(),
        searchStatusHomologous_rv = rv(character()),
        searchStatusOrthologous_rv = rv(character()),
        activePlotIdsHomologous_rv = rv(integer()),
        titlesHomologous_rv = rv(),
        existingPlotsHomologous_rv = rv(),
        fileDataHomologous_rv = rv(),
        chrNamesHomologous_rv = rv(),
        genSequencesHomologous_rv = rv(),
        plotSignaturesHomologous_rv = rv(),
        annotationPathsHomologous_rv = rv(),
        genomePathsHomologous_rv = rv(),
        organismInfoHomologous_rv = rv(),
        plotMetricsHomologous_rv = rv(),
        plotGeneMetaHomologous_rv = rv(),
        closeObserversBoundHomologous_rv = rv(character()),
        activePlotIdsOrthologous_rv = rv(c(1L, 2L, 3L)),
        titlesOrthologous_rv = rv(),
        existingPlotsOrthologous_rv = rv(),
        fileDataOrthologous_rv = rv(),
        chrNamesOrthologous_rv = rv(),
        genSequencesOrthologous_rv = rv(),
        plotSignaturesOrthologous_rv = rv(),
        annotationPathsOrthologous_rv = rv(),
        genomePathsOrthologous_rv = rv(),
        organismInfoOrthologous_rv = rv(),
        plotMetricsOrthologous_rv = rv(),
        plotGeneMetaOrthologous_rv = rv(),
        closeObserversBoundOrthologous_rv = rv(character()),
        homoRenderedPlotIds_rv = rv(character()),
        homoInsertedCardIds_rv = rv(character()),
        homoHydratedIsoformIds_rv = rv(character()),
        homoFooterOutputsBound_rv = rv(character()),
        homoDownloadOutputsBound_rv = rv(character()),
        homoPlotTimingTracker_rv = rv(),
        orthoRenderedPlotIds_rv = rv(character()),
        orthoInsertedCardIds_rv = rv(c("1")),
        orthoHydratedIsoformIds_rv = ortho_hydrated,
        orthoFooterOutputsBound_rv = rv(character()),
        orthoDownloadOutputsBound_rv = rv(c("1", "1_c", "2")),
        orthoPlotTimingTracker_rv = rv(),
        homoVisibleCount_rv = rv(1L),
        homoInitialVisibleCount = 1L,
        orthoVisibleCount_rv = rv(1L),
        orthoInitialVisibleCount = 1L,
        max_gene_length_homo_rv = rv(0),
        min_gene_coord_homo_rv = rv(Inf),
        max_gene_coord_homo_rv = rv(-Inf),
        max_gene_length_ortho_rv = rv(0),
        min_gene_coord_ortho_rv = rv(Inf),
        max_gene_coord_ortho_rv = rv(-Inf),
        orthoAlignedRenderCache_rv = rv(),
        orthoAlignedTrackCache_env = new.env(parent = emptyenv()),
        orthoAlignedSceneCache_env = new.env(parent = emptyenv()),
        orthoAlignedPlotCache_env = new.env(parent = emptyenv()),
        orthoAlignedSeqCache_env = new.env(parent = emptyenv()),
        orthoAlignedGcCache_env = new.env(parent = emptyenv()),
        orthoHomologyCache_env = new.env(parent = emptyenv()),
        clear_summary_cache_scope_fn = function(...) invisible(NULL),
        clear_analytics_cache_scope_fn = function(...) invisible(NULL),
        empty_plot_timing_tracker_fn = function() list(),
        drop_plot_timing_id_fn = function(...) invisible(NULL),
        mark_plot_ready_timing_fn = function(...) invisible(NULL),
        append_status_fn = function(...) invisible(NULL),
        emit_popup_status_fn = function(...) invisible(NULL)
    )

    shiny::withReactiveDomain(mock_session, shiny::isolate({
        domain$destroy_orthologous_plot_runtime("2")
        expect_identical(ortho_hydrated(), c("1_c", "3"))
        domain$clear_orthologous_visualizations()
        expect_identical(ortho_hydrated(), character(0))
    }))
})

test_that("orthologous download observer is scoped to inserted and hydrated cards and aligned anchor UI is lazy", {
    srv_txt <- paste(readLines(resolve_project_file("server.R"), warn = FALSE), collapse = "\n")

    anchor_start <- regexpr("output$ortho_aligned_anchor_ui <- renderUI({", srv_txt, fixed = TRUE)[[1L]]
    anchor_end <- regexpr('outputOptions(output, "ortho_aligned_anchor_ui"', srv_txt, fixed = TRUE)[[1L]]
    expect_gt(anchor_start, 0L)
    expect_gt(anchor_end, anchor_start)
    anchor_scope <- substr(srv_txt, anchor_start, anchor_end - 1L)
    mode_pos <- regexpr('if (!identical(current_mode, "aligned"))', anchor_scope, fixed = TRUE)[[1L]]
    ids_pos <- regexpr("alignedRepresentativePlotIdsOrthologous()", anchor_scope, fixed = TRUE)[[1L]]
    expect_gt(mode_pos, 0L)
    expect_gt(ids_pos, mode_pos)

    dl_pos <- regexpr("orthoDownloadOutputsBound()", srv_txt, fixed = TRUE)[[1L]]
    expect_gt(dl_pos, 0L)
    dl_window <- substr(srv_txt, max(1L, dl_pos - 700L), dl_pos + 100L)
    expect_match(dl_window, "orthoInsertedCardIds()", fixed = TRUE)
    expect_match(dl_window, "orthoHydratedIsoformIds()", fixed = TRUE)
    expect_false(grepl("activePlotIdsOrthologous()", dl_window, fixed = TRUE))
})
