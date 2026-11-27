library(testthat)

ensembl_link_root <- if (file.exists("R/gene_search_lib.R")) "." else file.path("..", "..")
ensembl_link_env <- new.env(parent = globalenv())
sys.source(file.path(ensembl_link_root, "R", "utils.R"), ensembl_link_env)
sys.source(file.path(ensembl_link_root, "R", "gene_search_lib.R"), ensembl_link_env)

test_that("gene records open the new Ensembl feature by stable ID", {
    build_link <- ensembl_link_env$build_ensembl_gene_link
    expect_identical(
        build_link("TRP1", "Arabidopsis thaliana", "Plantae", "ID=gene-AT5G17990;Dbxref=GeneID:832197"),
        list(url = "https://www.ensembl.org/id/AT5G17990?type=gene", direct = TRUE)
    )
    expect_identical(
        build_link("TP53", "Homo sapiens", "Animalia", "ID=gene-TP53;Dbxref=GeneID:7157,Ensembl:ENSG00000141510.18"),
        list(url = "https://www.ensembl.org/id/ENSG00000141510?type=gene", direct = TRUE)
    )
    expect_identical(
        build_link("dpp", "Drosophila melanogaster", "Animalia", "ID=gene-Dmel_CG9885;Dbxref=FlyBase:FBgn0000490"),
        list(url = "https://www.ensembl.org/id/FBgn0000490?type=gene", direct = TRUE)
    )
})

test_that("alias evidence can resolve a gene even when a card lacks the gene row", {
    aliases <- data.frame(
        term_type = c("ensembl_transcript_id", "ensembl_gene_id"),
        query_term_original = c("Zm00001eb165610_T001", "Zm00001eb165610")
    )
    link <- ensembl_link_env$build_ensembl_gene_link(
        "BX1", "Zea mays", "Plantae", gene_attributes = NA_character_,
        gene_meta = list(matched_gene_id = "gene-LOC542117", local_alias_terms = aliases)
    )
    expect_identical(link, list(url = "https://www.ensembl.org/id/Zm00001eb165610?type=gene", direct = TRUE))
})

test_that("absent or ambiguous gene IDs use an archived symbol search", {
    build_link <- ensembl_link_env$build_ensembl_gene_link
    expect_identical(
        build_link("A+B", "Oryza sativa Indica Group", "Plantae", "ID=gene-LOC1;Dbxref=GeneID:1"),
        list(url = "https://jun2026-plants.ensembl.org/Oryza_indica/Search/Results?q=A%2BB", direct = FALSE)
    )
    aliases <- data.frame(term_type = "ensembl_gene_id", query_term_original = c("ENSG00000141510", "ENSG00000012048"))
    expect_identical(
        build_link("TP53", "Homo sapiens", "Animalia", "ID=gene-TP53;Dbxref=Ensembl:ENST00000269305",
                   gene_meta = list(local_alias_terms = aliases)),
        list(url = "https://jun2026.archive.ensembl.org/Homo_sapiens/Search/Results?q=TP53", direct = FALSE)
    )
})
