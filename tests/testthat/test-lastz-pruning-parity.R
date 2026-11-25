library(testthat)

resolve_project_file <- function(...) {
    direct <- file.path(...)
    if (file.exists(direct)) direct else file.path("..", "..", ...)
}

test_that("vectorized prune_reference_overlaps_per_query matches reference subtraction across edge cases", {
    e <- new.env(parent = globalenv())
    sys.source(resolve_project_file("R", "utils.R"), envir = e)
    `%||%` <- e$`%||%`

    # Reference implementation (exact scalar subtraction logic)
    prune_ref <- function(df_segments) {
        if (!is.data.frame(df_segments) || nrow(df_segments) == 0L) {
            return(data.frame(stringsAsFactors = FALSE))
        }
        subtract_set <- function(s, e_bp, cov) {
            pending <- data.frame(start = s, end = e_bp, stringsAsFactors = FALSE)
            if (nrow(cov) == 0L) return(pending)
            for (ii in seq_len(nrow(cov))) {
                if (nrow(pending) == 0L) break
                cs <- cov$start[[ii]]; ce <- cov$end[[ii]]
                nxt <- list()
                for (jj in seq_len(nrow(pending))) {
                    ps <- pending$start[[jj]]; pe <- pending$end[[jj]]
                    if (ce < ps || cs > pe) {
                        nxt[[length(nxt) + 1L]] <- data.frame(start = ps, end = pe)
                    } else {
                        if (cs > ps) nxt[[length(nxt) + 1L]] <- data.frame(start = ps, end = cs - 1L)
                        if (ce < pe) nxt[[length(nxt) + 1L]] <- data.frame(start = ce + 1L, end = pe)
                    }
                }
                pending <- if (length(nxt) > 0L) do.call(rbind, nxt) else data.frame(start = numeric(0), end = numeric(0))
            }
            pending
        }
        split_piece <- function(seg, ps, pe) {
            d <- as.integer(ps - seg$ref_start)
            len <- as.integer(pe - ps + 1L)
            qls <- as.integer(seg$qry_lav_start + d)
            qle <- as.integer(qls + len - 1L)
            if (identical(as.character(seg$strand %||% "+"), "-")) {
                qps <- as.integer(seg$qry_width - qle + 1L)
                qpe <- as.integer(seg$qry_width - qls + 1L)
            } else {
                qps <- qls; qpe <- qle
            }
            qws <- suppressWarnings(as.integer(seg$query_window_start %||% NA_integer_))
            seg$ref_start <- as.numeric(ps)
            seg$ref_end <- as.numeric(pe)
            seg$qry_lav_start <- as.integer(qls)
            seg$qry_lav_end <- as.integer(qle)
            seg$qry_start <- as.numeric(qws + min(qps, qpe) - 1L)
            seg$qry_end <- as.numeric(qws + max(qps, qpe) - 1L)
            seg$segment_bp <- as.integer(len)
            seg
        }
        rows <- list(); k <- 0L
        split(df_segments, interaction(df_segments$query_plot_id, df_segments$strand, drop = TRUE)) |>
            lapply(function(g) {
                ord <- g[order(-g$identity_pct, -g$score, -g$segment_bp, g$ref_start, g$qry_start), , drop = FALSE]
                cov <- data.frame(start = numeric(0), end = numeric(0))
                for (i in seq_len(nrow(ord))) {
                    seg <- ord[i, , drop = FALSE]
                    unc <- subtract_set(as.integer(seg$ref_start[[1]]), as.integer(seg$ref_end[[1]]), cov)
                    if (nrow(unc) == 0L) next
                    for (j in seq_len(nrow(unc))) {
                        p <- split_piece(seg, unc$start[[j]], unc$end[[j]])
                        p$is_pruned <- as.logical(unc$start[[j]] != as.integer(seg$ref_start[[1]]) || unc$end[[j]] != as.integer(seg$ref_end[[1]]))
                        k <<- k + 1L; rows[[k]] <<- p
                    }
                    cov <- rbind(cov, data.frame(start = unc$start, end = unc$end))
                    cov <- cov[order(cov$start, cov$end), , drop = FALSE]
                }
            })
        out <- do.call(rbind, rows)
        if (!is.data.frame(out) || nrow(out) == 0L) return(data.frame(stringsAsFactors = FALSE))
        out[order(out$query_plot_id, out$strand, out$ref_start, out$qry_start), , drop = FALSE]
    }

    segs <- data.frame(
        query_plot_id = c("2", "2", "2", "2", "2", "2", "3", "3", "3"),
        strand = c("+", "+", "+", "+", "+", "+", "-", "-", "-"),
        ref_start = c(100, 150, 120, 80, 201, 180, 500, 520, 480),
        ref_end = c(149, 200, 170, 220, 250, 195, 560, 540, 590),
        qry_start = c(1000, 1050, 1020, 980, 1101, 1080, 2000, 2020, 1980),
        qry_end = c(1049, 1100, 1070, 1120, 1150, 1095, 2060, 2040, 2090),
        qry_lav_start = c(100, 150, 120, 80, 201, 180, 300, 320, 280),
        qry_lav_end = c(149, 200, 170, 220, 250, 195, 360, 340, 390),
        qry_width = rep(1000L, 9L),
        query_window_start = rep(901L, 9L),
        identity_pct = c(95, 95, 90, 80, 92, 70, 98, 99, 85),
        score = c(500, 500, 400, 300, 450, 200, 600, 700, 350),
        segment_bp = c(50L, 51L, 51L, 141L, 50L, 16L, 61L, 21L, 111L),
        stringsAsFactors = FALSE
    )

    got <- e$prune_reference_overlaps_per_query(segs)
    expected <- prune_ref(segs)
    rownames(got) <- NULL
    rownames(expected) <- NULL
    expect_identical(got, expected)

    # Empty input
    expect_identical(
        e$prune_reference_overlaps_per_query(segs[0, , drop = FALSE]),
        data.frame(stringsAsFactors = FALSE)
    )
})

test_that("vectorized Blocks containment and dominance pruning match scalar loops", {
    srv_lines <- readLines(resolve_project_file("server.R"), warn = FALSE)
    p1 <- grep("^\\s*prune_pip_contained_blocks\\s*<-", srv_lines)[[1L]]
    p2 <- grep("^\\s*chain_pip_local_blocks\\s*<-", srv_lines)[[1L]] - 1L
    env <- new.env(parent = globalenv())
    env$`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
    eval(parse(text = srv_lines[p1:p2]), envir = env)

    prune_contained_ref <- function(df_blocks, containment_threshold = 0.92, identity_slack = 0.25, require_query_containment = FALSE) {
        if (!is.data.frame(df_blocks) || nrow(df_blocks) <= 1L) return(df_blocks)
        ord <- order(
            -ifelse(is.finite(df_blocks$identity_num), df_blocks$identity_num, -Inf),
            -ifelse(is.finite(df_blocks$align_num), df_blocks$align_num, -Inf),
            -ifelse(is.finite(df_blocks$score_num), df_blocks$score_num, -Inf),
            -ifelse(is.finite(df_blocks$ref_span), df_blocks$ref_span, -Inf),
            -ifelse(is.finite(df_blocks$qry_span), df_blocks$qry_span, -Inf),
            df_blocks$ref_s, df_blocks$qry_axis_s
        )
        df_ord <- df_blocks[ord, , drop = FALSE]
        keep <- logical(nrow(df_ord)); kept <- list()
        for (ii in seq_len(nrow(df_ord))) {
            cur <- df_ord[ii, , drop = FALSE]
            crl <- max(1, as.numeric(cur$ref_e) - as.numeric(cur$ref_s) + 1)
            cql <- max(1, as.numeric(cur$qry_axis_e) - as.numeric(cur$qry_axis_s) + 1)
            cid <- suppressWarnings(as.numeric(cur$identity_num))
            cal <- suppressWarnings(as.numeric(cur$align_num))
            csc <- suppressWarnings(as.numeric(cur$score_num))
            cst <- trimws(as.character(cur$strand_state))
            sh <- FALSE
            for (kr in kept) {
                if (!identical(cst, kr$strand)) next
                ro <- max(0, min(as.numeric(cur$ref_e), kr$ref_e) - max(as.numeric(cur$ref_s), kr$ref_s) + 1)
                qo <- max(0, min(as.numeric(cur$qry_axis_e), kr$qry_e) - max(as.numeric(cur$qry_axis_s), kr$qry_s) + 1)
                si <- is.finite(kr$id) && (!is.finite(cid) || kr$id >= (cid - identity_slack))
                ss <- (is.finite(kr$al) && !is.finite(cal)) ||
                    (is.finite(kr$al) && is.finite(cal) && kr$al >= cal) ||
                    (is.finite(kr$sc) && is.finite(csc) && kr$sc >= csc)
                co <- (ro / crl) >= containment_threshold && (!isTRUE(require_query_containment) || (qo / cql) >= containment_threshold)
                if (co && si && ss) { sh <- TRUE; break }
            }
            if (!sh) {
                keep[[ii]] <- TRUE
                kept[[length(kept) + 1L]] <- list(
                    ref_s = as.numeric(cur$ref_s), ref_e = as.numeric(cur$ref_e),
                    qry_s = as.numeric(cur$qry_axis_s), qry_e = as.numeric(cur$qry_axis_e),
                    strand = cst, id = cid, al = cal, sc = csc
                )
            }
        }
        dk <- df_ord[keep, , drop = FALSE]
        dk[order(dk$strand_state, dk$ref_s, dk$qry_axis_s), , drop = FALSE]
    }

    df <- data.frame(
        ref_s = c(100, 102, 100, 105, 500, 505, 100),
        ref_e = c(400, 398, 395, 390, 900, 895, 399),
        qry_axis_s = c(1000, 1005, 5000, 1010, 2000, 2005, 1000),
        qry_axis_e = c(1300, 1295, 5295, 1290, 2400, 2395, 1299),
        ref_span = c(301, 297, 296, 286, 401, 391, 300),
        qry_span = c(301, 291, 296, 281, 401, 391, 300),
        identity_num = c(96.0, 95.8, 95.5, NA_real_, 92.0, 91.9, 95.9),
        align_num = c(301, 297, 296, 286, 401, NA_real_, 300),
        score_num = c(5000, 4800, 4700, 4500, 6000, 5900, 4900),
        strand_state = c("forward", "forward", "forward", "forward", "reverse", "reverse", "reverse"),
        stringsAsFactors = FALSE
    )

    expect_identical(
        env$prune_pip_contained_blocks(df, require_query_containment = FALSE),
        prune_contained_ref(df, require_query_containment = FALSE)
    )
    expect_identical(
        env$prune_pip_contained_blocks(df, require_query_containment = TRUE),
        prune_contained_ref(df, require_query_containment = TRUE)
    )

    disp <- data.frame(
        ref_genomic_start = c(1000, 1010, 1005, 3000),
        ref_genomic_end = c(1500, 1490, 1495, 3400),
        identity_pct = c(94.0, 93.9, 93.8, 88.0),
        align_len = c(501, 481, 491, 401),
        score = c(8000, 7500, 7600, 4000),
        strand_state = c("forward", "forward", "reverse", "reverse"),
        stringsAsFactors = FALSE
    )
    # With respect_strand = TRUE, reverse block 1005..1495 survives; with FALSE it is shadowed by forward 1000..1500
    keep_by_strand <- env$prune_display_blocks_by_reference_dominance(disp, respect_strand = TRUE)
    keep_any_strand <- env$prune_display_blocks_by_reference_dominance(disp, respect_strand = FALSE)
    expect_identical(nrow(keep_by_strand), 3L)
    expect_identical(nrow(keep_any_strand), 2L)
    expect_identical(keep_any_strand$ref_genomic_start, c(1000, 3000))
})
