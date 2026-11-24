# Data availability and reconstruction

CGeV separates versioned source code and metadata from production-scale
biological data. This keeps the Git repository reviewable while preserving the
assembly accessions and reconstruction information needed to reproduce an
analysis.

## Data included in this repository

The repository versions:

- application source, tests, and deployment configuration;
- `annotations/registry.tsv`, containing the 25 reference datasets used by the
  application;
- `genomes/registry.tsv` and `go_annotations/registry.tsv`;
- scripts used to build indexes, registries, and caches.

## Data maintained outside Git history

The following production assets are not committed because of their size and
update frequency:

- genome sequence files (`.2bit`, `.fa`, `.fna`, `.fasta`);
- bgzip-compressed annotations and Tabix indexes (`.gff.gz`, `.gff3.gz`,
  `.gtf.gz`, `.tbi`);
- GO annotation archives and generated ontology indexes;
- generated caches, logs, reports, uploads, and local configuration;
- desktop installers and packaged runtimes.

These assets are obtained from the public upstream providers identified by the
accessions in the registries and are mounted or installed at runtime. Dataset
packages used by CGeV Desktop are verified by checksum.

## Run the rice example with Docker

From the repository root, copy `.env.example` to `.env` if you have not already
done so. Use Docker with `linux/amd64` support, Compose 2.24.0 or later, and Python
3.8 or later. The example downloads the pinned rice reference `GCF_034140825.1`
from the CGeV dataset catalog, verifies its SHA-256, and prepares the local
volume directories. The download is about 141 MB.

```bash
export DOCKER_DEFAULT_PLATFORM=linux/amd64
example_root="$PWD/../cgev-rice"
python3 scripts/prepare_docker_rice_example.py "$example_root"

export CGV_ANNOTATIONS_DIR="$example_root/annotations"
export CGV_GENOMES_DIR="$example_root/genomes"
export CGV_GO_ANNOTATIONS_DIR="$example_root/go_annotations"
export CGV_DATA_DIR="$example_root/data"
export CGV_CACHE_DIR="$example_root/cache"
export CGV_NCBI_DOWNLOADS_DIR="$example_root/ncbi_downloads"

docker build -f deploy/docker/Dockerfile.dependencies -t cgv-deps:1.0.0 .
CGV_PORT=127.0.0.1:3838 APP_BACKGROUND_REPORTS_ENABLED=0 docker compose up -d --build cgv
```

The first dependency build downloads and compiles R packages. It took about
25 minutes in our test with an emulated amd64 container on Apple silicon.

When `http://localhost:3838/healthz.txt` returns `ok`, open
`http://localhost:3838`. Select **Multi-Gene Search** and **Oryza sativa ssp. japonica**.
Add `HKT1;1`, `HKT1;3`, `HKT1;4`, `HKT1;5`, `HKT2;1`, `HKT2;3`, and `HKT2;4`
to the batch and generate the visualization. Expect seven gene models with
`HKT1;5` resolved to `LOC4327757`. Run `docker compose down` to stop the example.

## Reconstruction

1. Choose an entry from `annotations/registry.tsv`.
2. Obtain the exact assembly and matching annotation release from its upstream
   provider, normally NCBI RefSeq/GenBank or Ensembl.
3. Follow [annotation reconstruction](../annotations/README.md) to bgzip and index
   the annotation.
4. Follow [genome reconstruction](../genomes/README.md) to prepare the matching
   2bit genome.
5. Place the assets at the registry paths or set the corresponding Docker
   volume variables from `.env.example`.
6. Record the CGeV version/commit, assembly accession, query, transcript,
   orientation, window, alignment threshold, and optional external-service
   results in the exported reproducibility package.

Network-backed results from STRING, Europe PMC, MyGene.info, NCBI Gene,
UniProt, or Ensembl may change independently of a CGeV release. Fixed local
assembly and annotation references provide the reproducible core of an
analysis.

## Archival policy

Each public software release should be tagged in GitHub and archived in Zenodo
for an immutable software DOI. A frozen dataset snapshot, when required by a
journal or funder, should be deposited as a separate data record rather than
added to Git history. The repository's `CITATION.cff` and `.zenodo.json` contain
the current software metadata.
