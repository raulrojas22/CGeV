#!/usr/bin/env Rscript
# Offline transport, cache identity and multisession parity regression for LASTZ.
e <- new.env(parent = baseenv())
sys.source("R/utils.R", envir = e)
e$unused_heavy_cache <- raw(2 * 1024^2)
stopifnot(identical(environment(e$lastz_canonical_future_worker), baseenv()))

# Verify every lastz_future_promise call site in server.R declares explicit globals and baseenv.
server_lines <- readLines("server.R", warn = FALSE)
call_idx <- grep("^\\s*lastz_future_promise\\(", server_lines)
stopifnot(length(call_idx) >= 5L)
for (idx in call_idx) {
    block <- paste(server_lines[idx:min(length(server_lines), idx + 25L)], collapse = "\n")
    stopifnot(
        grepl("envir\\s*=\\s*baseenv\\(\\)", block),
        grepl("globals\\s*=", block)
    )
}

# Verify lastz_ctx_cache_parts excludes plot_id and uses v3 schema.
parts_start <- grep("lastz_ctx_cache_parts <- function", server_lines)[1L]
parts_block <- paste(server_lines[parts_start:(parts_start + 35L)], collapse = "\n")
stopifnot(!grepl("plot_id", parts_block, fixed = TRUE))
key_start <- grep("lastz_alignment_cache_key <- function", server_lines)[1L]
key_block <- paste(server_lines[key_start:(key_start + 25L)], collapse = "\n")
stopifnot(grepl("lastz-align-v3", key_block, fixed = TRUE))

# Build synthetic genome and contexts inside a temporary public-like root.
local({
    tmp <- tempfile("lastz-future-")
    dir.create(file.path(tmp, "genomes"), recursive = TRUE)
    dir.create(file.path(tmp, "cache"), recursive = TRUE)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

    seq_a <- paste(rep(c("ATGCGTACGTAGCTAGCTAG", "CGATCGATGCTAGCTAGCTA", "TTAACCGGAATTCCGGTTAA"), 12L), collapse = "")
    seq_b <- paste0(substr(seq_a, 1L, 180L), "GGGCCC", substr(seq_a, 187L, nchar(seq_a)))
    fa_a <- file.path(tmp, "genomes", "ref.fa")
    fa_b <- file.path(tmp, "genomes", "qry.fa")
    writeLines(c(">chr1", seq_a), fa_a)
    writeLines(c(">chr2", seq_b), fa_b)

    ref_ctx <- list(
        plot_id = "17",
        organism_name = "Homo sapiens",
        genome_path = fa_a,
        seqid = "chr1",
        strand = "+",
        window_start = 1L,
        window_end = nchar(seq_a),
        has_genome = TRUE
    )
    qry_ctx <- list(
        plot_id = "1",
        organism_name = "Canis lupus familiaris",
        genome_path = fa_b,
        seqid = "chr2",
        strand = "+",
        window_start = 1L,
        window_end = nchar(seq_b),
        has_genome = TRUE
    )

    globals <- e$lastz_canonical_future_globals(
        cache_key = "lastz-align-v3-test-key",
        reference_ctx = ref_ctx,
        query_ctx = qry_ctx,
        engine = "lastz",
        base_dir = tmp,
        app_dir = ".",
        include_query_seq_debug = FALSE,
        empty_fields = c("blocks", "segments")
    )
    stopifnot(
        identical(names(globals), c(
            "lastz_canonical_future_worker", "cache_key", "reference_ctx",
            "query_ctx", "engine", "extra_args", "base_dir", "app_dir",
            "include_query_seq_debug", "empty_fields"
        )),
        length(serialize(globals, NULL)) < 20000L
    )

    # Verify rebind_lastz_alignment_result updates plot IDs and FASTA names on disk cache hits.
    synth <- list(
        status = "ok",
        query_width = nchar(seq_b),
        blocks = data.frame(
            name1 = "ref_17",
            name2 = "qry_1",
            ref_plot_id = "17",
            query_plot_id = "1",
            score = 100,
            stringsAsFactors = FALSE
        ),
        segments = data.frame(ref_plot_id = "17", query_plot_id = "1", identity_pct = 98, stringsAsFactors = FALSE),
        job = list(reference = ref_ctx, query = qry_ctx)
    )
    e$lastz_disk_cache_set("lastz-align-v3-rebind", synth, ref_ctx, qry_ctx, base_dir = tmp)
    ref_ctx_2 <- ref_ctx; ref_ctx_2$plot_id <- "99"
    qry_ctx_2 <- qry_ctx; qry_ctx_2$plot_id <- "42"
    rebound <- e$lastz_disk_cache_get("lastz-align-v3-rebind", ref_ctx_2, qry_ctx_2, base_dir = tmp)
    stopifnot(
        is.list(rebound),
        identical(rebound$blocks$name1, "ref_99"),
        identical(rebound$blocks$name2, "qry_42"),
        identical(rebound$blocks$ref_plot_id, "99"),
        identical(rebound$blocks$query_plot_id, "42"),
        identical(rebound$segments$ref_plot_id, "99"),
        identical(rebound$segments$query_plot_id, "42"),
        identical(rebound$job$reference$plot_id, "99"),
        identical(rebound$job$query$plot_id, "42")
    )

    # Multisession execution parity test (real separate R worker process).
    future::plan(future::multisession, workers = I(1L))
    on.exit(future::plan(future::sequential), add = TRUE)
    f <- promises::future_promise(
        lastz_canonical_future_worker(
            cache_key = cache_key,
            reference_ctx = reference_ctx,
            query_ctx = query_ctx,
            engine = engine,
            extra_args = extra_args,
            base_dir = base_dir,
            app_dir = app_dir,
            include_query_seq_debug = include_query_seq_debug,
            empty_fields = empty_fields
        ),
        envir = baseenv(),
        globals = globals,
        packages = character(),
        seed = FALSE
    )
    remote <- NULL; failure <- NULL; done <- FALSE
    promises::then(
        f,
        onFulfilled = function(x) { remote <<- x; done <<- TRUE },
        onRejected = function(err) { failure <<- err; done <<- TRUE }
    )
    deadline <- Sys.time() + 30
    while (!done && Sys.time() < deadline) later::run_now(0.05)
    stopifnot(done)
    if (!is.null(failure)) stop(failure)

    local_res <- e$run_cached_canonical_lastz(
        cache_key = "lastz-align-v3-test-key-local",
        reference_ctx = ref_ctx,
        query_ctx = qry_ctx,
        engine = "lastz",
        base_dir = tmp
    )
    stopifnot(
        is.list(remote$run),
        identical(remote$run$status, local_res$status),
        identical(remote$run$blocks, local_res$blocks),
        identical(remote$run$segments, local_res$segments)
    )
    if (isTRUE(e$resolve_lastz_binary()$available)) {
        stopifnot(
            identical(remote$run$status, "ok"),
            is.data.frame(remote$run$blocks),
            nrow(remote$run$blocks) >= 1L,
            isTRUE(remote$query_seq_result$ok),
            identical(remote$query_seq_result$len, as.integer(nchar(seq_b)))
        )
        # Reordered species cache hit must match a fresh run byte-for-byte including name1/name2.
        cached_reordered <- e$run_cached_canonical_lastz(
            cache_key = "lastz-align-v3-test-key",
            reference_ctx = ref_ctx_2,
            query_ctx = qry_ctx_2,
            engine = "lastz",
            base_dir = tmp
        )
        fresh_reordered <- e$run_cached_canonical_lastz(
            cache_key = "lastz-align-v3-test-key-reordered-fresh",
            reference_ctx = ref_ctx_2,
            query_ctx = qry_ctx_2,
            engine = "lastz",
            base_dir = tmp
        )
        stopifnot(
            identical(cached_reordered$blocks, fresh_reordered$blocks),
            identical(cached_reordered$segments, fresh_reordered$segments),
            identical(unique(cached_reordered$blocks$name1), "ref_99"),
            identical(unique(cached_reordered$blocks$name2), "qry_42")
        )
    }

    cat(
        "LASTZ explicit globals:", length(globals),
        "serialized bytes (fixture):", length(serialize(globals, NULL)),
        "status:", remote$run$status,
        "blocks:", if (is.data.frame(remote$run$blocks)) nrow(remote$run$blocks) else 0L,
        "\n"
    )
})
cat("lastz-future-globals-ok\n")
