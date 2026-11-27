test_that("vectorized parse_lastz_cigarx_segments matches scalar state machine across edge cases", {
    root <- if (file.exists("R/utils.R")) "." else "../.."
    e <- new.env(parent = globalenv())
    sys.source(file.path(root, "R/utils.R"), envir = e)
    `%||%` <- e$`%||%`

    ref_ctx <- list(
        plot_id = "1",
        seqid = "NC_000017.11",
        window_start = 7668421L,
        window_end = 7687490L
    )
    qry_ctx <- list(
        plot_id = "2",
        seqid = "NC_072417.2",
        window_start = 4400000L,
        window_end = 4420000L
    )

    # Scalar reference implementation matching the original op-by-op state machine
    parse_scalar_ref <- function(df_blocks, reference_ctx = NULL, query_ctx = NULL) {
        if (!is.data.frame(df_blocks) || nrow(df_blocks) == 0L || !"cigarx" %in% names(df_blocks)) {
            return(data.frame(stringsAsFactors = FALSE))
        }
        ctx_width <- function(ctx) {
            s <- suppressWarnings(as.integer((ctx %||% list())$window_start %||% NA_integer_))
            e <- suppressWarnings(as.integer((ctx %||% list())$window_end %||% NA_integer_))
            w <- e - s + 1L
            if (!is.finite(w) || w < 1L) NA_integer_ else as.integer(w)
        }
        ref_ws <- suppressWarnings(as.integer((reference_ctx %||% list())$window_start %||% 1L))
        qry_ws <- suppressWarnings(as.integer((query_ctx %||% list())$window_start %||% 1L))
        if (!is.finite(ref_ws)) ref_ws <- 1L
        if (!is.finite(qry_ws)) qry_ws <- 1L
        ref_w <- ctx_width(reference_ctx)
        qry_w <- ctx_width(query_ctx)
        rows <- list()
        for (i in seq_len(nrow(df_blocks))) {
            b <- df_blocks[i, , drop = FALSE]
            ct <- toupper(gsub("\\s+", "", trimws(as.character(b$cigarx[[1L]] %||% ""))))
            if (is.na(ct) || !nzchar(ct)) next
            m <- gregexpr("[0-9]*[=XID]", ct, perl = TRUE)[[1L]]
            if (length(m) == 0L || identical(m[[1L]], -1L)) next
            toks <- regmatches(ct, list(m))[[1L]]
            if (!identical(paste(toks, collapse = ""), ct)) next
            ops <- substring(toks, nchar(toks), nchar(toks))
            lt <- substring(toks, 1L, pmax(0L, nchar(toks) - 1L))
            lens <- suppressWarnings(as.integer(ifelse(nzchar(lt), lt, "1")))
            if (any(!is.finite(lens)) || any(lens < 1L)) next
            rc <- suppressWarnings(as.integer(b$start1[[1L]]))
            ql <- suppressWarnings(as.integer(min(b$start2_pos[[1L]], b$end2_pos[[1L]], na.rm = TRUE)))
            qh <- suppressWarnings(as.integer(max(b$start2_pos[[1L]], b$end2_pos[[1L]], na.rm = TRUE)))
            st <- if (identical(trimws(as.character(b$strand2[[1L]] %||% "+")), "-")) "-" else "+"
            qd <- if (identical(st, "-")) -1L else 1L
            qc <- if (identical(st, "-")) qh else ql
            if (!all(is.finite(c(rc, qc)))) next
            sr <- 0L; srs <- NA_integer_; sqs <- NA_integer_; sm <- 0L; sx <- 0L
            flush_it <- function() {
                bp <- as.integer(sm + sx)
                if (!is.finite(srs) || !is.finite(sqs) || bp < 1L) return(invisible(NULL))
                sr <<- sr + 1L
                rle <- as.integer(srs + bp - 1L)
                qpe <- as.integer(sqs + qd * (bp - 1L))
                qps <- min(sqs, qpe); qpe2 <- max(sqs, qpe)
                if (identical(st, "-") && is.finite(qry_w)) {
                    qas <- as.integer(qry_w - qpe2 + 1L); qae <- as.integer(qry_w - qps + 1L)
                } else {
                    qas <- as.integer(qps); qae <- as.integer(qpe2)
                }
                rows[[length(rows) + 1L]] <<- data.frame(
                    ref_plot_id = as.character((reference_ctx %||% list())$plot_id %||% ""),
                    query_plot_id = as.character((query_ctx %||% list())$plot_id %||% ""),
                    ref_seqid = as.character((reference_ctx %||% list())$seqid %||% ""),
                    query_seqid = as.character((query_ctx %||% list())$seqid %||% ""),
                    ref_start = as.numeric(ref_ws + srs - 1L),
                    ref_end = as.numeric(ref_ws + rle - 1L),
                    qry_start = as.numeric(qry_ws + qps - 1L),
                    qry_end = as.numeric(qry_ws + qpe2 - 1L),
                    ref_local_start = as.integer(srs),
                    ref_local_end = as.integer(rle),
                    qry_lav_start = as.integer(qas),
                    qry_lav_end = as.integer(qae),
                    strand = st,
                    identity_pct = 100 * as.numeric(sm) / as.numeric(bp),
                    segment_bp = bp,
                    alignment_id = as.integer(i),
                    segment_rank = as.integer(sr),
                    score = suppressWarnings(as.numeric(b$score[[1L]] %||% NA_real_)),
                    ref_width = ref_w,
                    qry_width = qry_w,
                    ref_window_start = as.integer(ref_ws),
                    query_window_start = as.integer(qry_ws),
                    source_engine = "lastz",
                    source_format = "general-cigarx",
                    stringsAsFactors = FALSE
                )
            }
            for (k in seq_along(ops)) {
                op <- ops[[k]]; rl <- lens[[k]]
                if (op %in% c("=", "X")) {
                    if (!is.finite(srs)) { srs <- rc; sqs <- qc }
                    if (identical(op, "=")) sm <- sm + rl else sx <- sx + rl
                    rc <- rc + rl; qc <- qc + qd * rl
                } else {
                    flush_it()
                    srs <- NA_integer_; sqs <- NA_integer_; sm <- 0L; sx <- 0L
                    if (identical(op, "I")) qc <- qc + qd * rl else if (identical(op, "D")) rc <- rc + rl
                }
            }
            flush_it()
        }
        out <- do.call(rbind, rows)
        if (!is.data.frame(out) || nrow(out) == 0L) return(data.frame(stringsAsFactors = FALSE))
        e$compute_gap_free_segment_identity(e$extract_gap_free_segments_from_alignment(out))
    }

    blocks <- data.frame(
        start1 = c(100L, 500L, 900L, 1200L, 1500L, 1800L, 2000L, 2200L, 2500L, 2800L, NA_integer_),
        start2_pos = c(50L, 1500L, 300L, 800L, 400L, 600L, 700L, 900L, 1000L, 1100L, 1200L),
        end2_pos = c(120L, 1300L, 350L, 820L, 420L, 610L, 710L, 910L, 1010L, 1110L, 1250L),
        strand2 = c("+", "-", "+", "-", "+", "+", "+", "+", "-", NA_character_, "+"),
        score = c(5000, 4200, 120, 800, 300, 50, 99, 10, 20, 30, 40),
        cigarx = c(
            "10=2X5I15=3D4X6=",       # mixed plus strand with I and D
            " 20= 1x 2d 3i 15= ",     # minus strand, whitespace, lowercase, consecutive D+I
            "100=",                   # single op
            "=X=I2=D",                # implicit count = 1 + trailing D
            "5I10=2X3D",              # leading I and trailing D
            "10I5D",                  # indels only -> no segments
            "10=3M5=",                # invalid op M -> skipped
            "0=10=",                  # zero length -> skipped
            "",                       # empty -> skipped
            NA_character_,            # NA -> skipped
            "25="                     # NA start1 -> skipped
        ),
        stringsAsFactors = FALSE
    )

    got <- e$parse_lastz_cigarx_segments(blocks, ref_ctx, qry_ctx)
    expected <- parse_scalar_ref(blocks, ref_ctx, qry_ctx)
    expect_identical(got, expected)

    # Without score column and without qry_width (NA window_end)
    blocks_no_score <- blocks[, setdiff(names(blocks), "score"), drop = FALSE]
    qry_ctx_no_w <- list(plot_id = "2", seqid = "NC_072417.2", window_start = 4400000L)
    expect_identical(
        e$parse_lastz_cigarx_segments(blocks_no_score, ref_ctx, qry_ctx_no_w),
        parse_scalar_ref(blocks_no_score, ref_ctx, qry_ctx_no_w)
    )

    # Empty / all-invalid inputs return empty data.frame
    expect_identical(
        e$parse_lastz_cigarx_segments(blocks[0, , drop = FALSE], ref_ctx, qry_ctx),
        data.frame(stringsAsFactors = FALSE)
    )
    expect_identical(
        e$parse_lastz_cigarx_segments(blocks[6:11, , drop = FALSE], ref_ctx, qry_ctx),
        data.frame(stringsAsFactors = FALSE)
    )
})
