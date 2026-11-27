test_that("get_short_chromosome_name resolves assembly reports eagerly on cold cache", {
    root <- if (file.exists("R/utils.R")) "." else "../.."
    e <- new.env(parent = globalenv())
    sys.source(file.path(root, "R/utils.R"), envir = e)

    tmp_dir <- tempfile("chr_label_report_")
    dir.create(tmp_dir, recursive = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

    gff_path <- file.path(tmp_dir, "dummy.gff")
    writeLines("##gff-version 3", gff_path)

    report_path <- file.path(tmp_dir, "assembly_report.txt")
    writeLines(c(
        "# Sequence-Name\tSequence-Role\tAssigned-Molecule\tAssigned-Molecule-Location/Type\tGenBank-Accn\tRelationship\tRefSeq-Accn\tAssembly-Unit\tSequence-Length\tUCSC-style-name",
        "11\tassembled-molecule\t11\tChromosome\tCM001004.3\t=\tNC_000077.7\tPrimary Assembly\t121973369\tchr11",
        "5\tassembled-molecule\t5\tChromosome\tCM021965.1\t=\tNC_049226.1\tPrimary Assembly\t89562946\tchr5",
        "11\tassembled-molecule\t11\tChromosome\tCM088196.1\t=\tNC_091694.1\tPrimary Assembly\t61566247\tchr11",
        "19\tassembled-molecule\t19\tChromosome\tCM054450.2\t=\tNC_072417.2\tPrimary Assembly\t99595324\tchr19",
        "3L\tassembled-molecule\t3L\tChromosome\tCM030344.1\t=\tNC_054375.1\tPrimary Assembly\t161426102\tchr3L",
        "5\tassembled-molecule\t5\tChromosome\tCM098878.1\t=\tNC_133180.1\tPrimary Assembly\t78929807\tchr5",
        "17\tassembled-molecule\t17\tChromosome\tCM000679.2\t=\tNC_000017.11\tPrimary Assembly\t83257441\tchr17"
    ), report_path)

    # Confirm cold cache (assembly report has NOT been pre-warmed yet).
    rep_key <- normalizePath(report_path, winslash = "/", mustWork = FALSE)
    expect_false(exists(rep_key, envir = e$.assembly_report_cache, inherits = FALSE))

    expect_identical(e$get_short_chromosome_name("NC_000077.7", gff_path, use_report_map = TRUE, report_path = report_path), "11")
    expect_true(exists(rep_key, envir = e$.assembly_report_cache, inherits = FALSE))
    expect_identical(e$get_short_chromosome_name("NC_049226.1", gff_path, use_report_map = TRUE, report_path = report_path), "5")
    expect_identical(e$get_short_chromosome_name("NC_091694.1", gff_path, use_report_map = TRUE, report_path = report_path), "11")
    expect_identical(e$get_short_chromosome_name("NC_072417.2", gff_path, use_report_map = TRUE, report_path = report_path), "19")
    expect_identical(e$get_short_chromosome_name("NC_054375.1", gff_path, use_report_map = TRUE, report_path = report_path), "3L")
    expect_identical(e$get_short_chromosome_name("NC_133180.1", gff_path, use_report_map = TRUE, report_path = report_path), "5")
    expect_identical(e$get_short_chromosome_name("NC_000017.11", gff_path, use_report_map = TRUE, report_path = report_path), "17")
})

test_that("get_short_chromosome_name uses GFF region annotations and falls back to full accession without inventing Chr digits", {
    root <- if (file.exists("R/utils.R")) "." else "../.."
    e <- new.env(parent = globalenv())
    sys.source(file.path(root, "R/utils.R"), envir = e)

    tmp_dir <- tempfile("chr_label_gff_")
    dir.create(tmp_dir, recursive = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

    gff_path <- file.path(tmp_dir, "annotated.gff")
    writeLines(c(
        "##gff-version 3",
        "NC_000077.7\tRefSeq\tregion\t1\t121973369\t.\t+\t.\tID=NC_000077.7:1..121973369;Name=11;chromosome=11;genome=chromosome",
        "NC_054375.1\tRefSeq\tregion\t1\t161426102\t.\t+\t.\tID=NC_054375.1:1..161426102;Name=3L;chromosome=3L;genome=chromosome",
        "NC_099999.1\tRefSeq\tregion\t1\t500000\t.\t+\t.\tID=NC_099999.1:1..500000;Name=X;genome=chromosome",
        "NC_088888.1\tRefSeq\tregion\t1\t10000\t.\t+\t.\tID=NC_088888.1:1..10000;Name=NC_088888.1;chromosome=Unknown;genome=genomic"
    ), gff_path)

    expect_identical(e$get_short_chromosome_name("NC_000077.7", gff_path, use_report_map = FALSE), "11")
    expect_identical(e$get_short_chromosome_name("NC_054375.1", gff_path, use_report_map = FALSE), "3L")
    expect_identical(e$get_short_chromosome_name("NC_099999.1", gff_path, use_report_map = FALSE), "X")
    # Unknown/unannotated NC_* accessions must preserve the full accession rather than inventing "Chr 88888" or "Chr 77".
    expect_identical(e$get_short_chromosome_name("NC_088888.1", gff_path, use_report_map = FALSE), "NC_088888.1")
    expect_identical(e$get_short_chromosome_name("NC_000077.7", "", use_report_map = FALSE), "NC_000077.7")
    expect_identical(e$get_short_chromosome_name("NC_049226.1", file.path(tmp_dir, "missing.gff"), use_report_map = FALSE), "NC_049226.1")
})

test_that("get_short_chromosome_name resolves tabix GFF region rows beyond line 2000 without assembly report", {
    skip_if_not_installed("Rsamtools")
    skip_if_not_installed("GenomicRanges")
    skip_if_not_installed("IRanges")

    root <- if (file.exists("R/utils.R")) "." else "../.."
    e <- new.env(parent = globalenv())
    sys.source(file.path(root, "R/utils.R"), envir = e)

    tmp_dir <- tempfile("chr_label_tabix_")
    dir.create(tmp_dir, recursive = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

    gff_plain <- file.path(tmp_dir, "deep.gff")
    # Put >2,050 rows on NC_000067.7 so NC_000077.7's region row is well past the 2,000-line header scan.
    pad_rows <- sprintf("NC_000067.7\tRefSeq\texon\t%d\t%d\t.\t+\t.\tID=e%d", seq_len(2050L) * 10L, seq_len(2050L) * 10L + 5L, seq_len(2050L))
    writeLines(c(
        "##gff-version 3",
        "NC_000067.7\tRefSeq\tregion\t1\t195154279\t.\t+\t.\tID=NC_000067.7:1..195154279;Name=1;chromosome=1",
        pad_rows,
        "NC_000077.7\tRefSeq\tregion\t1\t121973369\t.\t+\t.\tID=NC_000077.7:1..121973369;Name=11;chromosome=11",
        "NC_000077.7\tRefSeq\tgene\t69471174\t69482699\t.\t+\t.\tID=gene-Trp53;Name=Trp53"
    ), gff_plain)
    gff_bgz <- Rsamtools::bgzip(gff_plain, dest = paste0(gff_plain, ".gz"), overwrite = TRUE)
    Rsamtools::indexTabix(gff_bgz, format = "gff")

    expect_identical(e$get_short_chromosome_name("NC_000067.7", gff_bgz, use_report_map = FALSE), "1")
    expect_identical(e$get_short_chromosome_name("NC_000077.7", gff_bgz, use_report_map = FALSE), "11")
    # Missing sequence ID in tabix must cleanly keep the full accession without warning or fabricating digits.
    expect_identical(e$get_short_chromosome_name("NC_091694.1", gff_bgz, use_report_map = FALSE), "NC_091694.1")
})
