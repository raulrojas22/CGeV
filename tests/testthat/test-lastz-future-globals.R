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
        blocks = data.frame(ref_plot_id = "17", query_plot_id = "1", stringsAsFactors = FALSE),
        segments = data.frame(ref_plot_id = "17", query_plot_id = "1", stringsAsFactors = FALSE),
        job = list(reference = ref_ctx, query = qry_ctx)
    )
    ref_ctx_2 <- ref_ctx; ref_ctx_2$plot_id <- "99"
    qry_ctx_2 <- qry_ctx; qry_ctx_2$plot_id <- "42"
    rebound <- e$rebind_lastz_alignment_result(synth, reference_ctx = ref_ctx_2, query_ctx = qry_ctx_2)
    expect_identical(rebound$blocks$ref_plot_id, "99")
    expect_identical(rebound$blocks$query_plot_id, "42")
    expect_identical(rebound$segments$ref_plot_id, "99")
    expect_identical(rebound$segments$query_plot_id, "42")
    expect_identical(rebound$job$reference$plot_id, "99")
    expect_identical(rebound$job$query$plot_id, "42")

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
