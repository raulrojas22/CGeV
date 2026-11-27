test_that("all 25 preloaded organisms resolve cleanly by NCBI taxid", {
    root <- if (file.exists("R/taxonomic_ordering.R")) "." else "../.."
    e <- new.env(parent = baseenv())
    sys.source(file.path(root, "R/taxonomic_ordering.R"), envir = e)

    reg <- utils::read.delim(file.path(root, "annotations/registry.tsv"), stringsAsFactors = FALSE)
    expect_equal(nrow(reg), 25L)

    for (i in seq_len(nrow(reg))) {
        prof <- e$resolve_organism_taxonomic_profile(list(
            name = reg$organism[[i]],
            taxid = reg$taxid[[i]],
            kingdom = reg$kingdom[[i]]
        ))
        expect_true(isTRUE(prof$matched), info = reg$organism[[i]])
        expect_identical(prof$match_source, "taxid", info = reg$organism[[i]])
        expect_gt(length(prof$lineage), 5L)
    }
})

test_that("TP53 vertebrates order phylogenetically in anchored and unanchored modes", {
    root <- if (file.exists("R/taxonomic_ordering.R")) "." else "../.."
    e <- new.env(parent = baseenv())
    sys.source(file.path(root, "R/taxonomic_ordering.R"), envir = e)

    # Deliberately alphabetical input (matching the original submission order)
    org_map <- list(
        canis = list(name = "Canis lupus familiaris", taxid = 9615L, kingdom = "Animalia"),
        danio = list(name = "Danio rerio", taxid = 7955L, kingdom = "Animalia"),
        equus = list(name = "Equus caballus", taxid = 9796L, kingdom = "Animalia"),
        homo  = list(name = "Homo sapiens", taxid = 9606L, kingdom = "Animalia"),
        mus   = list(name = "Mus musculus", taxid = 10090L, kingdom = "Animalia"),
        pan   = list(name = "Pan troglodytes", taxid = 9598L, kingdom = "Animalia"),
        xen   = list(name = "Xenopus laevis", taxid = 8355L, kingdom = "Animalia")
    )
    ids <- names(org_map)
    expected_human <- c("homo", "pan", "mus", "canis", "equus", "xen", "danio")

    expect_identical(
        e$order_plot_ids_taxonomically(ids, organism_map = org_map, reference_id = "homo"),
        expected_human
    )
    expect_identical(
        e$order_plot_ids_taxonomically(ids, organism_map = org_map, reference_id = NULL),
        expected_human
    )

    # Anchoring on zebrafish places amphibian closest, then mammals in nested clade order
    zebrafish_order <- e$order_plot_ids_taxonomically(ids, organism_map = org_map, reference_id = "danio")
    expect_identical(zebrafish_order[[1L]], "danio")
    expect_identical(zebrafish_order[[2L]], "xen")
    expect_identical(tail(zebrafish_order, 1L), "homo")
})

test_that("plant species and unknown user genomes order cleanly and deterministically", {
    root <- if (file.exists("R/taxonomic_ordering.R")) "." else "../.."
    e <- new.env(parent = baseenv())
    sys.source(file.path(root, "R/taxonomic_ordering.R"), envir = e)

    org_map <- list(
        tomato  = list(name = "Solanum lycopersicum", taxid = 4081L, kingdom = "Plantae"),
        maize   = list(name = "Zea mays", taxid = 4577L, kingdom = "Plantae"),
        brachy  = list(name = "Brachypodium distachyon", taxid = 15368L, kingdom = "Plantae"),
        indica  = list(name = "Oryza sativa Indica Group", taxid = 39946L, kingdom = "Plantae"),
        japonica = list(name = "Oryza sativa ssp. japonica", taxid = 39947L, kingdom = "Plantae"),
        arab    = list(name = "Arabidopsis thaliana", taxid = 3702L, kingdom = "Plantae"),
        custom  = list(name = "Mystery species X", taxid = NA_integer_, kingdom = "")
    )
    ord <- e$order_plot_ids_taxonomically(names(org_map), organism_map = org_map, reference_id = "japonica")
    expect_identical(ord[1:4], c("japonica", "indica", "brachy", "maize"))
    expect_identical(tail(ord, 1L), "custom")
    expect_setequal(ord, names(org_map))
})
