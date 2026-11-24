#!/usr/bin/env python3
"""Download the pinned CGeV rice dataset for the Docker quickstart."""

import argparse
import hashlib
import json
import shutil
import tempfile
from pathlib import Path
from urllib.error import HTTPError, URLError
from urllib.parse import urljoin
from urllib.request import urlopen
from zipfile import BadZipFile, ZipFile


DESKTOP = Path(__file__).resolve().parents[1] / "desktop"
RICE = "oryza_sativa_ssp_japonica_gcf_034140825_1_asm3414082v1_genomic"
DATA_DIRECTORIES = {"annotations", "genomes", "go_annotations", "data"}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="New directory for the example dataset")
    destination = parser.parse_args().output.resolve()
    if destination.exists():
        parser.error(f"Output directory already exists: {destination}")

    catalog_url = json.loads((DESKTOP / "data-manifest.json").read_text(encoding="utf-8"))["catalogUrl"]
    manifest = DESKTOP / "dataset-packages" / f"{RICE}.manifest.json"
    package = json.loads(manifest.read_text(encoding="utf-8"))["package"]
    package_url = urljoin(catalog_url, package["url"])

    try:
        with tempfile.TemporaryDirectory(prefix="cgev-rice-", dir=destination.parent) as temporary:
            staging = Path(temporary)
            archive_path = staging / package["fileName"]
            print(f"Downloading {archive_path.name}", flush=True)
            digest = hashlib.sha256()
            with urlopen(package_url, timeout=60) as response, archive_path.open("wb") as archive:
                while chunk := response.read(1024 * 1024):
                    digest.update(chunk)
                    archive.write(chunk)
            if digest.hexdigest() != package["sha256"]:
                parser.error("Downloaded dataset does not match the SHA-256 in the release manifest")

            data_root = staging / "dataset"
            with ZipFile(archive_path) as archive:
                entries = [name for name in archive.namelist() if name.split("/", 1)[0] in DATA_DIRECTORIES]
                archive.extractall(data_root, entries)
            (data_root / "cache").mkdir()
            (data_root / "ncbi_downloads").mkdir()

            destination.mkdir()
            try:
                for child in data_root.iterdir():
                    child.rename(destination / child.name)
            except BaseException:
                shutil.rmtree(destination)
                raise
    except HTTPError as error:
        parser.error(f"Dataset download failed with HTTP {error.code}")
    except (URLError, TimeoutError):
        parser.error("Could not download the dataset from the CGeV catalog")
    except (OSError, BadZipFile) as error:
        parser.error(str(error))

    print(f"Rice reference GCF_034140825.1 ready in {destination}")


if __name__ == "__main__":
    main()
