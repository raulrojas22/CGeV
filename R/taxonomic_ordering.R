# Deterministic, offline-first taxonomic ordering for Cross-Species comparisons.
# Uses NCBI Taxonomy lineages (keyed by taxid, scientific name, or genus) so
# ordering runs in < 1 ms without de novo phylogenetic tree inference.

if (!exists("%||%", mode = "function")) {
    `%||%` <- function(x, y) if (is.null(x)) y else x
}

cgv_normalize_taxon_key <- function(x) {
    txt <- tolower(trimws(as.character(x %||% "")))
    if (!length(txt) || !nzchar(txt)) {
        return("")
    }
    txt <- gsub("[^a-z0-9]+", " ", txt)
    trimws(gsub("\\s+", " ", txt))
}

cgv_extract_taxon_genus <- function(x) {
    norm <- cgv_normalize_taxon_key(x)
    if (!nzchar(norm)) {
        return("")
    }
    toks <- strsplit(norm, " ", fixed = TRUE)[[1L]]
    toks <- toks[nzchar(toks)]
    if (length(toks) >= 1L) toks[[1L]] else ""
}

cgv_extract_taxon_binomial <- function(x) {
    norm <- cgv_normalize_taxon_key(x)
    if (!nzchar(norm)) {
        return("")
    }
    toks <- strsplit(norm, " ", fixed = TRUE)[[1L]]
    toks <- toks[nzchar(toks)]
    if (length(toks) >= 2L) paste(toks[[1L]], toks[[2L]]) else if (length(toks) == 1L) toks[[1L]] else ""
}

cgv_taxonomic_lineage_catalog <- function() {
    # Shared taxonomic prefixes (NCBI Taxonomy backbone)
    vert_tetra <- c(
        "Eukaryota", "Opisthokonta", "Metazoa", "Eumetazoa", "Bilateria",
        "Deuterostomia", "Chordata", "Craniata", "Vertebrata", "Gnathostomata",
        "Teleostomi", "Euteleostomi", "Sarcopterygii", "Dipnotetrapodomorpha",
        "Tetrapoda"
    )
    amniota <- c(vert_tetra, "Amniota")
    mammalia <- c(amniota, "Mammalia")
    boreoeutheria <- c(mammalia, "Theria", "Eutheria", "Boreoeutheria")
    euarchontoglires <- c(boreoeutheria, "Euarchontoglires")
    primates <- c(euarchontoglires, "Primates", "Haplorrhini", "Simiiformes", "Catarrhini")
    hominidae <- c(primates, "Hominoidea", "Hominidae")
    rodentia <- c(euarchontoglires, "Glires", "Rodentia")
    laurasiatheria <- c(boreoeutheria, "Laurasiatheria")
    carnivora <- c(laurasiatheria, "Carnivora")
    sauropsida <- c(amniota, "Sauropsida")
    aves <- c(sauropsida, "Archelosauria", "Archosauria", "Dinosauria", "Saurischia", "Theropoda", "Aves")
    actinopterygii <- c(
        "Eukaryota", "Opisthokonta", "Metazoa", "Eumetazoa", "Bilateria",
        "Deuterostomia", "Chordata", "Craniata", "Vertebrata", "Gnathostomata",
        "Teleostomi", "Euteleostomi", "Actinopterygii", "Actinopteri", "Neopterygii",
        "Teleostei"
    )
    ecdysozoa <- c(
        "Eukaryota", "Opisthokonta", "Metazoa", "Eumetazoa", "Bilateria",
        "Protostomia", "Ecdysozoa"
    )
    insecta <- c(ecdysozoa, "Panarthropoda", "Arthropoda", "Mandibulata", "Pancrustacea", "Hexapoda", "Insecta")
    ascomycota <- c("Eukaryota", "Opisthokonta", "Fungi", "Dikarya", "Ascomycota")
    saccharomyceta <- c(ascomycota, "Saccharomyceta")
    saccharomycetales <- c(saccharomyceta, "Saccharomycotina", "Saccharomycetes", "Saccharomycetales")
    pezizomycotina <- c(saccharomyceta, "Pezizomycotina", "Leotiomyceta")
    angiosperms <- c(
        "Eukaryota", "Viridiplantae", "Streptophyta", "Streptophytina",
        "Embryophyta", "Tracheophyta", "Euphyllophyta", "Spermatophyta",
        "Magnoliopsida", "Mesangiospermae"
    )
    poaceae <- c(angiosperms, "Liliopsida", "Petrosaviidae", "Commelinids", "Poales", "Poaceae")
    poaceae_bop <- c(poaceae, "BOP clade")
    poaceae_pacmad <- c(poaceae, "PACMAD clade")
    pentapetalae <- c(angiosperms, "Eudicotyledons", "Gunneridae", "Pentapetalae")
    rosids <- c(pentapetalae, "Rosids")
    malvids <- c(rosids, "Malvids")
    fabids <- c(rosids, "Fabids")
    asterids <- c(pentapetalae, "Asterids")

    entry <- function(tree_order, taxids, names, genera, kingdom, lineage) {
        list(
            tree_order = as.numeric(tree_order),
            taxids = as.integer(taxids),
            names = as.character(names),
            genera = as.character(genera),
            kingdom = tolower(as.character(kingdom)),
            lineage = as.character(lineage)
        )
    }

    list(
        # --- Animalia: Primates ---
        entry(10, c(9606L), c("Homo sapiens", "human"), c("homo"), "animalia",
            c(hominidae, "Homininae", "Homo", "Homo sapiens")),
        entry(12, c(9598L), c("Pan troglodytes", "chimpanzee"), c("pan"), "animalia",
            c(hominidae, "Homininae", "Pan", "Pan troglodytes")),
        entry(14, c(9593L, 9595L), c("Gorilla gorilla"), c("gorilla"), "animalia",
            c(hominidae, "Homininae", "Gorilla")),
        entry(16, c(9600L, 9601L), c("Pongo abelii", "Pongo pygmaeus"), c("pongo"), "animalia",
            c(hominidae, "Ponginae", "Pongo")),
        entry(18, c(9544L, 9541L), c("Macaca mulatta", "Macaca fascicularis"), c("macaca"), "animalia",
            c(primates, "Cercopithecoidea", "Cercopithecidae", "Macaca")),
        entry(19, c(9555L), c("Papio anubis"), c("papio"), "animalia",
            c(primates, "Cercopithecoidea", "Cercopithecidae", "Papio")),
        entry(20, c(9483L), c("Callithrix jacchus"), c("callithrix"), "animalia",
            c(euarchontoglires, "Primates", "Haplorrhini", "Simiiformes", "Platyrrhini", "Callitrichidae", "Callithrix")),

        # --- Animalia: Rodentia & Lagomorpha (Euarchontoglires) ---
        entry(30, c(10090L), c("Mus musculus", "mouse"), c("mus"), "animalia",
            c(rodentia, "Myomorpha", "Muroidea", "Muridae", "Murinae", "Mus", "Mus musculus")),
        entry(32, c(10116L), c("Rattus norvegicus", "rat"), c("rattus"), "animalia",
            c(rodentia, "Myomorpha", "Muroidea", "Muridae", "Murinae", "Rattus")),
        entry(35, c(10141L), c("Cavia porcellus"), c("cavia"), "animalia",
            c(rodentia, "Hystricomorpha", "Caviidae", "Cavia")),
        entry(38, c(9986L), c("Oryctolagus cuniculus"), c("oryctolagus"), "animalia",
            c(euarchontoglires, "Glires", "Lagomorpha", "Leporidae", "Oryctolagus")),

        # --- Animalia: Laurasiatheria ---
        entry(50, c(9615L, 9612L), c("Canis lupus familiaris", "Canis lupus", "dog"), c("canis"), "animalia",
            c(carnivora, "Caniformia", "Canidae", "Canis", "Canis lupus familiaris")),
        entry(52, c(9669L), c("Mustela putorius furo"), c("mustela"), "animalia",
            c(carnivora, "Caniformia", "Mustelidae", "Mustela")),
        entry(53, c(9646L), c("Ailuropoda melanoleuca"), c("ailuropoda"), "animalia",
            c(carnivora, "Caniformia", "Ursidae", "Ailuropoda")),
        entry(55, c(9685L), c("Felis catus"), c("felis"), "animalia",
            c(carnivora, "Feliformia", "Felidae", "Felis")),
        entry(60, c(9796L), c("Equus caballus", "horse"), c("equus"), "animalia",
            c(laurasiatheria, "Perissodactyla", "Equidae", "Equus", "Equus caballus")),
        entry(65, c(9823L), c("Sus scrofa", "pig"), c("sus"), "animalia",
            c(laurasiatheria, "Artiodactyla", "Suina", "Suidae", "Sus", "Sus scrofa")),
        entry(67, c(9913L), c("Bos taurus", "cow"), c("bos"), "animalia",
            c(laurasiatheria, "Artiodactyla", "Ruminantia", "Bovidae", "Bos")),
        entry(68, c(9940L), c("Ovis aries"), c("ovis"), "animalia",
            c(laurasiatheria, "Artiodactyla", "Ruminantia", "Bovidae", "Ovis")),
        entry(69, c(9925L), c("Capra hircus"), c("capra"), "animalia",
            c(laurasiatheria, "Artiodactyla", "Ruminantia", "Bovidae", "Capra")),
        entry(70, c(9739L), c("Tursiops truncatus"), c("tursiops"), "animalia",
            c(laurasiatheria, "Artiodactyla", "Whippomorpha", "Cetacea", "Delphinidae", "Tursiops")),
        entry(75, c(9430L), c("Desmodus rotundus", "common vampire bat", "vampire bat"), c("desmodus"), "animalia",
            c(laurasiatheria, "Chiroptera", "Yangochiroptera", "Phyllostomidae", "Desmodontinae", "Desmodus", "Desmodus rotundus")),

        # --- Animalia: Other Mammalia ---
        entry(82, c(9785L), c("Loxodonta africana"), c("loxodonta"), "animalia",
            c(mammalia, "Theria", "Eutheria", "Afrotheria", "Proboscidea", "Elephantidae", "Loxodonta")),
        entry(86, c(13616L), c("Monodelphis domestica"), c("monodelphis"), "animalia",
            c(mammalia, "Theria", "Metatheria", "Didelphimorphia", "Didelphidae", "Monodelphis")),
        entry(90, c(9258L), c("Ornithorhynchus anatinus"), c("ornithorhynchus"), "animalia",
            c(mammalia, "Monotremata", "Ornithorhynchidae", "Ornithorhynchus")),

        # --- Animalia: Sauropsida (Aves & Reptilia) ---
        entry(100, c(9031L), c("Gallus gallus", "chicken"), c("gallus"), "animalia",
            c(aves, "Galloanserae", "Galliformes", "Phasianidae", "Gallus")),
        entry(102, c(9103L), c("Meleagris gallopavo"), c("meleagris"), "animalia",
            c(aves, "Galloanserae", "Galliformes", "Phasianidae", "Meleagris")),
        entry(104, c(8839L), c("Anas platyrhynchos"), c("anas"), "animalia",
            c(aves, "Galloanserae", "Anseriformes", "Anatidae", "Anas")),
        entry(106, c(59729L), c("Taeniopygia guttata"), c("taeniopygia"), "animalia",
            c(aves, "Neoaves", "Passeriformes", "Estrildidae", "Taeniopygia")),
        entry(112, c(28377L), c("Anolis carolinensis"), c("anolis"), "animalia",
            c(sauropsida, "Lepidosauria", "Squamata", "Dactyloidae", "Anolis")),
        entry(114, c(13735L), c("Pelodiscus sinensis"), c("pelodiscus"), "animalia",
            c(sauropsida, "Archelosauria", "Testudines", "Trionychidae", "Pelodiscus")),

        # --- Animalia: Amphibia ---
        entry(125, c(8355L, 8364L), c("Xenopus laevis", "Xenopus tropicalis", "African clawed frog"), c("xenopus"), "animalia",
            c(vert_tetra, "Amphibia", "Batrachia", "Anura", "Pipidae", "Xenopus", "Xenopus laevis")),
        entry(128, c(8296L), c("Ambystoma mexicanum"), c("ambystoma"), "animalia",
            c(vert_tetra, "Amphibia", "Batrachia", "Caudata", "Ambystomatidae", "Ambystoma")),

        # --- Animalia: Actinopterygii ---
        entry(140, c(7955L), c("Danio rerio", "zebrafish"), c("danio"), "animalia",
            c(actinopterygii, "Osteoglossocephalai", "Clupeocephala", "Otomorpha", "Ostariophysi", "Otophysi", "Cypriniphysae", "Cypriniformes", "Cyprinoidei", "Danionidae", "Danioninae", "Danio", "Danio rerio")),
        entry(144, c(8030L), c("Salmo salar"), c("salmo"), "animalia",
            c(actinopterygii, "Osteoglossocephalai", "Clupeocephala", "Euteleosteomorpha", "Protacanthopterygii", "Salmoniformes", "Salmonidae", "Salmo")),
        entry(145, c(8022L), c("Oncorhynchus mykiss"), c("oncorhynchus"), "animalia",
            c(actinopterygii, "Osteoglossocephalai", "Clupeocephala", "Euteleosteomorpha", "Protacanthopterygii", "Salmoniformes", "Salmonidae", "Oncorhynchus")),
        entry(148, c(8090L), c("Oryzias latipes"), c("oryzias"), "animalia",
            c(actinopterygii, "Osteoglossocephalai", "Clupeocephala", "Euteleosteomorpha", "Neoteleostei", "Acanthomorphata", "Ovalentaria", "Beloniformes", "Adrianichthyidae", "Oryzias")),
        entry(150, c(31033L), c("Takifugu rubripes"), c("takifugu"), "animalia",
            c(actinopterygii, "Osteoglossocephalai", "Clupeocephala", "Euteleosteomorpha", "Neoteleostei", "Acanthomorphata", "Eupercaria", "Tetraodontiformes", "Tetraodontidae", "Takifugu")),
        entry(152, c(69293L), c("Gasterosteus aculeatus"), c("gasterosteus"), "animalia",
            c(actinopterygii, "Osteoglossocephalai", "Clupeocephala", "Euteleosteomorpha", "Neoteleostei", "Acanthomorphata", "Eupercaria", "Perciformes", "Gasterosteidae", "Gasterosteus")),
        entry(154, c(8049L), c("Gadus morhua"), c("gadus"), "animalia",
            c(actinopterygii, "Osteoglossocephalai", "Clupeocephala", "Euteleosteomorpha", "Neoteleostei", "Acanthomorphata", "Paracanthomorphacea", "Gadiformes", "Gadidae", "Gadus")),

        # --- Animalia: Protostomia (Arthropoda & Nematoda) ---
        entry(170, c(7227L), c("Drosophila melanogaster", "fruit fly"), c("drosophila"), "animalia",
            c(insecta, "Dicondylia", "Pterygota", "Neoptera", "Endopterygota", "Diptera", "Brachycera", "Muscomorpha", "Ephydroidea", "Drosophilidae", "Drosophilinae", "Drosophila", "Drosophila melanogaster")),
        entry(173, c(7165L), c("Anopheles gambiae"), c("anopheles"), "animalia",
            c(insecta, "Dicondylia", "Pterygota", "Neoptera", "Endopterygota", "Diptera", "Nematocera", "Culicidae", "Anopheles")),
        entry(174, c(7159L), c("Aedes aegypti"), c("aedes"), "animalia",
            c(insecta, "Dicondylia", "Pterygota", "Neoptera", "Endopterygota", "Diptera", "Nematocera", "Culicidae", "Aedes")),
        entry(176, c(7460L), c("Apis mellifera"), c("apis"), "animalia",
            c(insecta, "Dicondylia", "Pterygota", "Neoptera", "Endopterygota", "Hymenoptera", "Apidae", "Apis")),
        entry(178, c(7091L), c("Bombyx mori"), c("bombyx"), "animalia",
            c(insecta, "Dicondylia", "Pterygota", "Neoptera", "Endopterygota", "Lepidoptera", "Bombycidae", "Bombyx")),
        entry(179, c(7070L), c("Tribolium castaneum"), c("tribolium"), "animalia",
            c(insecta, "Dicondylia", "Pterygota", "Neoptera", "Endopterygota", "Coleoptera", "Tenebrionidae", "Tribolium")),
        entry(190, c(6239L), c("Caenorhabditis elegans", "nematode"), c("caenorhabditis"), "animalia",
            c(ecdysozoa, "Nematoda", "Chromadorea", "Rhabditida", "Rhabditina", "Rhabditomorpha", "Rhabditoidea", "Rhabditidae", "Peloderinae", "Caenorhabditis", "Caenorhabditis elegans")),
        entry(194, c(6279L), c("Brugia malayi"), c("brugia"), "animalia",
            c(ecdysozoa, "Nematoda", "Chromadorea", "Rhabditida", "Spirurina", "Onchocercidae", "Brugia")),

        # --- Fungi ---
        entry(220, c(4932L, 559292L), c("Saccharomyces cerevisiae"), c("saccharomyces"), "fungi",
            c(saccharomycetales, "Saccharomycetaceae", "Saccharomyces", "Saccharomyces cerevisiae")),
        entry(225, c(5476L, 237561L), c("Candida albicans"), c("candida"), "fungi",
            c(saccharomycetales, "Debaryomycetaceae", "Candida/Lodderomyces clade", "Candida", "Candida albicans")),
        entry(235, c(367110L, 5141L), c("Neurospora crassa"), c("neurospora"), "fungi",
            c(pezizomycotina, "Sordariomyceta", "Sordariomycetes", "Sordariomycetidae", "Sordariales", "Sordariaceae", "Neurospora", "Neurospora crassa")),
        entry(240, c(332648L, 40559L), c("Botrytis cinerea B05.10", "Botrytis cinerea"), c("botrytis"), "fungi",
            c(pezizomycotina, "Sordariomyceta", "Leotiomycetes", "Helotiales", "Sclerotiniaceae", "Botrytis", "Botrytis cinerea")),
        entry(245, c(746128L, 162425L), c("Aspergillus fumigatus", "Aspergillus nidulans"), c("aspergillus"), "fungi",
            c(pezizomycotina, "Eurotiomycetes", "Eurotiales", "Aspergillaceae", "Aspergillus")),
        entry(252, c(4896L), c("Schizosaccharomyces pombe"), c("schizosaccharomyces"), "fungi",
            c(ascomycota, "Taphrinomycotina", "Schizosaccharomycetes", "Schizosaccharomycetales", "Schizosaccharomycetaceae", "Schizosaccharomyces")),

        # --- Plantae: Monocots (Poaceae) ---
        entry(300, c(39947L), c("Oryza sativa ssp. japonica", "Oryza sativa Japonica Group", "Oryza sativa japonica"), c("oryza"), "plantae",
            c(poaceae_bop, "Oryzoideae", "Oryzeae", "Oryzinae", "Oryza", "Oryza sativa", "Oryza sativa Japonica Group")),
        entry(301, c(39946L), c("Oryza sativa Indica Group", "Oryza sativa ssp. indica", "Oryza sativa indica"), c("oryza_indica"), "plantae",
            c(poaceae_bop, "Oryzoideae", "Oryzeae", "Oryzinae", "Oryza", "Oryza sativa", "Oryza sativa Indica Group")),
        entry(305, c(15368L), c("Brachypodium distachyon"), c("brachypodium"), "plantae",
            c(poaceae_bop, "Pooideae", "Brachypodieae", "Brachypodium", "Brachypodium distachyon")),
        entry(307, c(4565L), c("Triticum aestivum"), c("triticum"), "plantae",
            c(poaceae_bop, "Pooideae", "Triticeae", "Triticum")),
        entry(308, c(4513L), c("Hordeum vulgare"), c("hordeum"), "plantae",
            c(poaceae_bop, "Pooideae", "Triticeae", "Hordeum")),
        entry(315, c(4577L), c("Zea mays", "maize", "corn"), c("zea"), "plantae",
            c(poaceae_pacmad, "Panicoideae", "Andropogonodae", "Andropogoneae", "Tripsacinae", "Zea", "Zea mays")),
        entry(317, c(4558L), c("Sorghum bicolor"), c("sorghum"), "plantae",
            c(poaceae_pacmad, "Panicoideae", "Andropogonodae", "Andropogoneae", "Sorghum")),
        entry(319, c(4555L), c("Setaria italica", "Setaria viridis"), c("setaria"), "plantae",
            c(poaceae_pacmad, "Panicoideae", "Paniceae", "Setaria")),

        # --- Plantae: Eudicots (Rosids -> Malvids, Fabids, Vitales) ---
        entry(340, c(3702L), c("Arabidopsis thaliana"), c("arabidopsis"), "plantae",
            c(malvids, "Brassicales", "Brassicaceae", "Camelineae", "Arabidopsis", "Arabidopsis thaliana")),
        entry(342, c(3708L, 3711L), c("Brassica napus", "Brassica rapa", "Brassica oleracea"), c("brassica"), "plantae",
            c(malvids, "Brassicales", "Brassicaceae", "Brassiceae", "Brassica")),
        entry(350, c(3750L), c("Malus domestica", "apple"), c("malus"), "plantae",
            c(fabids, "Rosales", "Rosaceae", "Amygdaloideae", "Maleae", "Malus", "Malus domestica")),
        entry(352, c(101020L, 57918L), c("Fragaria vesca subsp. vesca", "Fragaria vesca", "strawberry"), c("fragaria"), "plantae",
            c(fabids, "Rosales", "Rosaceae", "Rosoideae", "Potentilleae", "Fragariinae", "Fragaria", "Fragaria vesca")),
        entry(358, c(3885L), c("Phaseolus vulgaris", "common bean"), c("phaseolus"), "plantae",
            c(fabids, "Fabales", "Fabaceae", "Papilionoideae", "Phaseoleae", "Phaseolus", "Phaseolus vulgaris")),
        entry(360, c(3847L), c("Glycine max", "soybean"), c("glycine"), "plantae",
            c(fabids, "Fabales", "Fabaceae", "Papilionoideae", "Phaseoleae", "Glycine")),
        entry(362, c(3880L), c("Medicago truncatula"), c("medicago"), "plantae",
            c(fabids, "Fabales", "Fabaceae", "Papilionoideae", "Trifolieae", "Medicago")),
        entry(366, c(3694L), c("Populus trichocarpa"), c("populus"), "plantae",
            c(fabids, "Malpighiales", "Salicaceae", "Populus")),
        entry(372, c(29760L), c("Vitis vinifera", "grape"), c("vitis"), "plantae",
            c(rosids, "Vitales", "Vitaceae", "Vitis", "Vitis vinifera")),

        # --- Plantae: Eudicots (Asterids) ---
        entry(385, c(4081L), c("Solanum lycopersicum", "tomato"), c("solanum"), "plantae",
            c(asterids, "Lamiids", "Solanales", "Solanaceae", "Solanoideae", "Solaneae", "Solanum", "Solanum lycopersicum")),
        entry(387, c(4097L, 4100L), c("Nicotiana tabacum", "Nicotiana benthamiana"), c("nicotiana"), "plantae",
            c(asterids, "Lamiids", "Solanales", "Solanaceae", "Nicotianoideae", "Nicotiana")),
        entry(389, c(4072L), c("Capsicum annuum"), c("capsicum"), "plantae",
            c(asterids, "Lamiids", "Solanales", "Solanaceae", "Solanoideae", "Capsicum")),
        entry(392, c(4232L), c("Helianthus annuus"), c("helianthus"), "plantae",
            c(asterids, "Campanulids", "Asterales", "Asteraceae", "Helianthus")),

        # --- Plantae: Bryophytes & Green Algae ---
        entry(410, c(3218L), c("Physcomitrium patens", "Physcomitrella patens"), c("physcomitrium", "physcomitrella"), "plantae",
            c("Eukaryota", "Viridiplantae", "Streptophyta", "Streptophytina", "Embryophyta", "Bryophyta", "Physcomitrium")),
        entry(415, c(3197L), c("Marchantia polymorpha"), c("marchantia"), "plantae",
            c("Eukaryota", "Viridiplantae", "Streptophyta", "Streptophytina", "Embryophyta", "Marchantiophyta", "Marchantia")),
        entry(420, c(3055L), c("Chlamydomonas reinhardtii"), c("chlamydomonas"), "plantae",
            c("Eukaryota", "Viridiplantae", "Chlorophyta", "Chlorophyceae", "Chlamydomonas"))
    )
}

.cgv_taxonomic_index_cache <- new.env(parent = emptyenv())

cgv_get_taxonomic_index <- function() {
    if (exists("index", envir = .cgv_taxonomic_index_cache, inherits = FALSE)) {
        return(get("index", envir = .cgv_taxonomic_index_cache, inherits = FALSE))
    }
    catalog <- cgv_taxonomic_lineage_catalog()
    by_taxid <- list()
    by_name <- list()
    by_genus <- list()
    for (item in catalog) {
        for (tid in item$taxids) {
            if (is.finite(tid) && !is.na(tid) && tid > 0L) {
                by_taxid[[as.character(tid)]] <- item
            }
        }
        for (nm in item$names) {
            key <- cgv_normalize_taxon_key(nm)
            if (nzchar(key)) {
                by_name[[key]] <- item
            }
        }
        for (gn in item$genera) {
            gkey <- cgv_normalize_taxon_key(gn)
            if (nzchar(gkey) && is.null(by_genus[[gkey]])) {
                by_genus[[gkey]] <- item
            }
        }
    }
    idx <- list(by_taxid = by_taxid, by_name = by_name, by_genus = by_genus)
    assign("index", idx, envir = .cgv_taxonomic_index_cache)
    idx
}

resolve_organism_taxonomic_profile <- function(org_info = NULL, fallback_name = "") {
    idx <- cgv_get_taxonomic_index()
    org_name <- trimws(as.character(tryCatch(org_info$name, error = function(e) "") %||% ""))
    if (!nzchar(org_name)) {
        org_name <- trimws(as.character(fallback_name %||% ""))
    }
    kingdom_raw <- tolower(trimws(as.character(tryCatch(org_info$kingdom, error = function(e) "") %||% "")))
    taxid_val <- suppressWarnings(as.integer(tryCatch(org_info$taxid, error = function(e) NA_integer_) %||% NA_integer_))
    if (length(taxid_val) != 1L || is.na(taxid_val) || taxid_val <= 0L) {
        taxid_val <- NA_integer_
    }

    hit <- NULL
    match_source <- "fallback"

    if (!is.na(taxid_val)) {
        hit <- idx$by_taxid[[as.character(taxid_val)]] %||% NULL
        if (!is.null(hit)) match_source <- "taxid"
    }

    norm_name <- cgv_normalize_taxon_key(org_name)
    if (is.null(hit) && nzchar(norm_name)) {
        hit <- idx$by_name[[norm_name]] %||% NULL
        if (!is.null(hit)) match_source <- "name"
    }

    if (is.null(hit) && nzchar(norm_name)) {
        binom <- cgv_extract_taxon_binomial(norm_name)
        if (nzchar(binom)) {
            hit <- idx$by_name[[binom]] %||% NULL
            if (!is.null(hit)) match_source <- "binomial"
        }
    }

    genus <- cgv_extract_taxon_genus(norm_name)
    if (is.null(hit) && nzchar(genus)) {
        hit <- idx$by_genus[[genus]] %||% NULL
        if (!is.null(hit)) match_source <- "genus"
    }

    if (!is.null(hit)) {
        lineage <- as.character(hit$lineage)
        if (identical(match_source, "genus") && length(lineage) > 1L) {
            # Trim species leaf when matched only at genus level so distinct
            # species in the same genus share up to genus depth without
            # claiming identical species identity.
            genus_pos <- which(tolower(lineage) == genus)
            if (length(genus_pos) > 0L) {
                lineage <- lineage[seq_len(genus_pos[[1L]])]
            }
        }
        return(list(
            name = org_name,
            taxid = taxid_val,
            kingdom = if (nzchar(hit$kingdom)) hit$kingdom else kingdom_raw,
            lineage = lineage,
            tree_order = as.numeric(hit$tree_order),
            matched = TRUE,
            match_source = match_source
        ))
    }

    # Kingdom-level graceful fallback for arbitrary user-supplied genomes
    if (kingdom_raw %in% c("animalia", "metazoa")) {
        return(list(
            name = org_name,
            taxid = taxid_val,
            kingdom = "animalia",
            lineage = c("Eukaryota", "Opisthokonta", "Metazoa"),
            tree_order = 205,
            matched = FALSE,
            match_source = "kingdom"
        ))
    }
    if (kingdom_raw %in% c("fungi")) {
        return(list(
            name = org_name,
            taxid = taxid_val,
            kingdom = "fungi",
            lineage = c("Eukaryota", "Opisthokonta", "Fungi"),
            tree_order = 265,
            matched = FALSE,
            match_source = "kingdom"
        ))
    }
    if (kingdom_raw %in% c("plantae", "plants", "viridiplantae")) {
        return(list(
            name = org_name,
            taxid = taxid_val,
            kingdom = "plantae",
            lineage = c("Eukaryota", "Viridiplantae"),
            tree_order = 435,
            matched = FALSE,
            match_source = "kingdom"
        ))
    }

    list(
        name = org_name,
        taxid = taxid_val,
        kingdom = kingdom_raw,
        lineage = character(0),
        tree_order = 900,
        matched = FALSE,
        match_source = "none"
    )
}

cgv_taxonomic_lca_depth <- function(lineage_a, lineage_b) {
    a <- tolower(trimws(as.character(lineage_a %||% character(0))))
    b <- tolower(trimws(as.character(lineage_b %||% character(0))))
    n <- min(length(a), length(b))
    if (n == 0L) {
        return(0L)
    }
    depth <- 0L
    for (k in seq_len(n)) {
        if (identical(a[[k]], b[[k]])) {
            depth <- k
        } else {
            break
        }
    }
    as.integer(depth)
}

order_plot_ids_taxonomically <- function(ids,
                                         organism_map = list(),
                                         reference_id = NULL,
                                         titles_map = list()) {
    ids_chr <- as.character(ids %||% character(0))
    if (length(ids_chr) <= 1L) {
        return(ids_chr)
    }

    ref_chr <- trimws(as.character(reference_id %||% ""))
    has_ref <- nzchar(ref_chr) && ref_chr %in% ids_chr

    profiles <- lapply(ids_chr, function(pid) {
        org_info <- tryCatch(organism_map[[pid]], error = function(e) NULL)
        fallback <- ""
        if (is.null(org_info) || !nzchar(trimws(as.character(org_info$name %||% "")))) {
            ttl <- trimws(as.character(tryCatch(titles_map[[pid]], error = function(e) "") %||% ""))
            if (nzchar(ttl)) {
                fallback <- trimws(strsplit(ttl, "|", fixed = TRUE)[[1L]][1L])
            }
        }
        resolve_organism_taxonomic_profile(org_info = org_info, fallback_name = fallback)
    })
    names(profiles) <- ids_chr

    tree_orders <- vapply(ids_chr, function(pid) as.numeric(profiles[[pid]]$tree_order %||% 900), numeric(1))
    matched_flags <- vapply(ids_chr, function(pid) isTRUE(profiles[[pid]]$matched), logical(1))
    name_keys <- vapply(ids_chr, function(pid) cgv_normalize_taxon_key(profiles[[pid]]$name %||% pid), character(1))
    load_idx <- seq_along(ids_chr)

    if (!has_ref) {
        ord <- order(!matched_flags, tree_orders, name_keys, load_idx)
        return(ids_chr[ord])
    }

    ref_profile <- profiles[[ref_chr]]
    ref_lineage <- ref_profile$lineage %||% character(0)
    ref_tree_order <- as.numeric(ref_profile$tree_order %||% 900)

    is_ref <- ids_chr == ref_chr
    lca_depths <- vapply(ids_chr, function(pid) {
        if (identical(pid, ref_chr)) {
            return(10000L)
        }
        cgv_taxonomic_lca_depth(ref_lineage, profiles[[pid]]$lineage)
    }, integer(1))

    # Break ties among equidistant taxa by proximity along the cladistic
    # traversal order so clades remain nested relative to the chosen reference.
    tree_dist <- abs(tree_orders - ref_tree_order)

    ord <- order(
        !is_ref,
        -lca_depths,
        !matched_flags,
        tree_dist,
        tree_orders,
        name_keys,
        load_idx
    )
    ids_chr[ord]
}
