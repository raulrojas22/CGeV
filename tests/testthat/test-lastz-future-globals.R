test_that("LASTZ future worker is isolated from lib_env and rebinds cached plot IDs", {
    root <- if (file.exists("R/utils.R")) "." else "../.."
    e <- new.env(parent = baseenv())
    sys.source(file.path(root, "R/utils.R"), envir = e)
    e$unused_heavy_cache <- raw(2 * 1024^2)

    expect_identical(environment(e$lastz_canonical_future_worker), baseenv())

    ref_ctx <- list(
        plot_id = "17",
        organism_name = "Homo sapiens",
        genome_path = "/tmp/ref.2bit",
        seqid = "chr17",
        strand = "-",
        window_start = 100L,
        window_end = 500L
    )
    qry_ctx <- list(
        plot_id = "1",
        organism_name = "Canis lupus familiaris",
        genome_path = "/tmp/qry.2bit",
        seqid = "chr5",
        strand = "-",
        window_start = 200L,
        window_end = 600L
    )
    globals <- e$lastz_canonical_future_globals(
        cache_key = "lastz-align-v3-unit",
        reference_ctx = ref_ctx,
        query_ctx = qry_ctx
    )
    expect_lt(length(serialize(globals, NULL)), 20000L)

    synth <- list(
        status = "ok",
        blocks = data.frame(
            name1 = "ref_17",
            name2 = "qry_1",
            ref_plot_id = "17",
            query_plot_id = "1",
            stringsAsFactors = FALSE
        ),
        segments = data.frame(ref_plot_id = "17", query_plot_id = "1", stringsAsFactors = FALSE),
        job = list(reference = ref_ctx, query = qry_ctx)
    )
    ref_ctx_2 <- ref_ctx; ref_ctx_2$plot_id <- "99"
    qry_ctx_2 <- qry_ctx; qry_ctx_2$plot_id <- "42"
    rebound <- e$rebind_lastz_alignment_result(synth, reference_ctx = ref_ctx_2, query_ctx = qry_ctx_2)
    expect_identical(rebound$blocks$name1, "ref_99")
    expect_identical(rebound$blocks$name2, "qry_42")
    expect_identical(rebound$blocks$ref_plot_id, "99")
    expect_identical(rebound$blocks$query_plot_id, "42")
    expect_identical(rebound$segments$ref_plot_id, "99")
    expect_identical(rebound$segments$query_plot_id, "42")
    expect_identical(rebound$job$reference$plot_id, "99")
    expect_identical(rebound$job$query$plot_id, "42")

    # End-to-end fresh vs cached-after-reorder parity when lastz binary is available.
    if (isTRUE(e$resolve_lastz_binary()$available)) {
        tmp <- tempfile("lastz-rebind-parity-")
        dir.create(file.path(tmp, "genomes"), recursive = TRUE)
        dir.create(file.path(tmp, "cache"), recursive = TRUE)
        on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
        seq_a <- paste(rep(c("ATGCGTACGTAGCTAGCTAG", "CGATCGATGCTAGCTAGCTA", "TTAACCGGAATTCCGGTTAA"), 10L), collapse = "")
        seq_b <- paste0(substr(seq_a, 1L, 120L), "GGGCCC", substr(seq_a, 127L, nchar(seq_a)))
        fa_a <- file.path(tmp, "genomes", "ref.fa")
        fa_b <- file.path(tmp, "genomes", "qry.fa")
        writeLines(c(">chr1", seq_a), fa_a)
        writeLines(c(">chr2", seq_b), fa_b)
        r1 <- list(plot_id = "17", organism_name = "Homo sapiens", genome_path = fa_a, seqid = "chr1", strand = "+", window_start = 1L, window_end = nchar(seq_a), has_genome = TRUE)
        q1 <- list(plot_id = "2", organism_name = "Canis lupus", genome_path = fa_b, seqid = "chr2", strand = "+", window_start = 1L, window_end = nchar(seq_b), has_genome = TRUE)
        r2 <- r1; r2$plot_id <- "99"
        q2 <- q1; q2$plot_id <- "42"
        first_run <- e$run_cached_canonical_lastz("lastz-align-v3-rebind-parity", r1, q1, base_dir = tmp)
        cached_reordered <- e$run_cached_canonical_lastz("lastz-align-v3-rebind-parity", r2, q2, base_dir = tmp)
        fresh_reordered <- e$run_cached_canonical_lastz("lastz-align-v3-rebind-fresh", r2, q2, base_dir = tmp)
        expect_identical(first_run$status, "ok")
        expect_gt(nrow(cached_reordered$blocks), 0L)
        expect_identical(cached_reordered$blocks, fresh_reordered$blocks)
        expect_identical(cached_reordered$segments, fresh_reordered$segments)
        expect_identical(unique(cached_reordered$blocks$name1), "ref_99")
        expect_identical(unique(cached_reordered$blocks$name2), "qry_42")
    }

    server_lines <- readLines(file.path(root, "server.R"), warn = FALSE)
    call_idx <- grep("^\\s*lastz_future_promise\\(", server_lines)
    expect_gte(length(call_idx), 5L)
    for (idx in call_idx) {
        block <- paste(server_lines[idx:min(length(server_lines), idx + 25L)], collapse = "\n")
        expect_true(grepl("envir\\s*=\\s*baseenv\\(\\)", block))
        expect_true(grepl("globals\\s*=", block))
    }
    parts_start <- grep("lastz_ctx_cache_parts <- function", server_lines)[1L]
    parts_block <- paste(server_lines[parts_start:(parts_start + 35L)], collapse = "\n")
    expect_false(grepl("plot_id", parts_block, fixed = TRUE))
})

test_that("LASTZ reset transition ignores pure redraws but preserves real changes", {
    root <- if (file.exists("R/utils.R")) "." else "../.."
    e <- new.env(parent = baseenv())
    sys.source(file.path(root, "R/utils.R"), envir = e)

    init_sig <- list(ids = character(0), ref_id = "", span = "", order = "")
    # 1. Initial species load triggers initial signature setup/reset.
    t1 <- e$resolve_lastz_reset_transition(init_sig, c("1", "17", "43"), raw_ref = "", span = "gene", order = "load")
    expect_true(t1$should_reset)
    expect_identical(t1$eff_ref, "1")

    # 2. Explicit reference selection triggers reset.
    t2 <- e$resolve_lastz_reset_transition(t1$sig, c("1", "17", "43"), raw_ref = "17", span = "gene", order = "load")
    expect_true(t2$should_reset)
    expect_identical(t2$eff_ref, "17")

    # 3. Pure UI redraw (raw_ref transiently empty, no other change) must NOT reset
    #    (neither post-run nor mid-run).
    t3 <- e$resolve_lastz_reset_transition(t2$sig, c("1", "17", "43"), raw_ref = "", span = "gene", order = "load")
    expect_false(t3$should_reset)
    expect_identical(t3$eff_ref, "17")

    # 4. Window change while raw_ref is transiently empty MUST reset and keep ref "17".
    t4 <- e$resolve_lastz_reset_transition(t2$sig, c("1", "17", "43"), raw_ref = "", span = "5kb", order = "load")
    expect_true(t4$should_reset)
    expect_identical(t4$eff_ref, "17")
    expect_identical(t4$sig$span, "5kb")

    # 5. Once selector redraw completes and re-emits raw_ref="17" for the same "5kb" span, no double reset.
    t5 <- e$resolve_lastz_reset_transition(t4$sig, c("1", "17", "43"), raw_ref = "17", span = "5kb", order = "load")
    expect_false(t5$should_reset)

    # 6. Species set change while raw_ref is transiently empty MUST reset.
    t6 <- e$resolve_lastz_reset_transition(t5$sig, c("1", "17", "43", "50"), raw_ref = "", span = "5kb", order = "load")
    expect_true(t6$should_reset)
    expect_identical(t6$eff_ref, "17")

    # 7. Pure track order change (or reordering the same species set) must NOT
    #    discard completed LASTZ alignments.
    t7 <- e$resolve_lastz_reset_transition(t6$sig, c("50", "17", "1", "43"), raw_ref = "", span = "5kb", order = "taxonomic")
    expect_false(t7$should_reset)
    expect_identical(t7$eff_ref, "17")

    # 8. Removing the previous reference species while raw_ref is empty MUST reset to first available ID.
    t8 <- e$resolve_lastz_reset_transition(t7$sig, c("1", "43", "50"), raw_ref = "", span = "5kb", order = "taxonomic")
    expect_true(t8$should_reset)
    expect_identical(t8$eff_ref, "1")

    # 9. Explicit reference switch during a run MUST reset.
    t9 <- e$resolve_lastz_reset_transition(t8$sig, c("1", "43", "50"), raw_ref = "43", span = "5kb", order = "taxonomic")
    expect_true(t9$should_reset)
    expect_identical(t9$eff_ref, "43")

    # 10. Clearing all species resets cleanly.
    t10 <- e$resolve_lastz_reset_transition(t9$sig, character(0), raw_ref = "", span = "5kb", order = "taxonomic")
    expect_true(t10$should_reset)
    expect_identical(t10$eff_ref, "")

    server_txt <- paste(readLines(file.path(root, "server.R"), warn = FALSE), collapse = "\n")
    expect_gte(length(gregexpr("resolve_lastz_reset_transition\\(", server_txt)[[1L]]), 2L)
})

test_that("LASTZ Blocks footer window uses aligned engine coordinates rather than padded display axis", {
    root <- if (file.exists("R/utils.R")) "." else "../.."
    e <- new.env(parent = baseenv())
    sys.source(file.path(root, "R/utils.R"), envir = e)

    # Human TP53 gene body is 19,070 bp (7,668,421-7,687,490); padded plot axis was 20,214 bp.
    w <- e$resolve_lastz_aligned_reference_window(
        ref_ctx = list(window_start = 7668421L, window_end = 7687490L),
        fallback_start = 7667849L,
        fallback_end = 7688062L
    )
    expect_identical(w$start, 7668421L)
    expect_identical(w$end, 7687490L)
    expect_identical(w$bp, 19070L)

    # Fallback works only when ref_ctx lacks valid coordinates.
    w_fb <- e$resolve_lastz_aligned_reference_window(
        ref_ctx = list(window_start = NA_integer_, window_end = NA_integer_),
        fallback_start = 100L,
        fallback_end = 500L
    )
    expect_identical(w_fb$bp, 401L)

    server_lines <- readLines(file.path(root, "server.R"), warn = FALSE)
    footer_idx <- grep("output\\$ortho_pip_footer <-", server_lines)[1L]
    footer_block <- paste(server_lines[footer_idx:(footer_idx + 45L)], collapse = "\n")
    expect_true(grepl("resolve_lastz_aligned_reference_window\\(", footer_block))
})
