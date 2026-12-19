#!/usr/bin/env python3
"""Verify the deposited input files and stage OOH and O*NET observations."""
import argparse
import gzip
import hashlib
import json
from pathlib import Path
import shutil
import tarfile

ROOT = Path(__file__).resolve().parents[1]
REFERENCE = ROOT / "data/reference"


def digest(path):
    with path.open("rb") as handle:
        return hashlib.file_digest(handle, "sha256").hexdigest()


def prepare():
    manifest = json.loads((ROOT / "input_manifest.json").read_text())
    for name, checksum in manifest.items():
        path = ROOT / name
        if not path.is_file():
            raise FileNotFoundError(f"Missing input file: {name}")
        if digest(path) != checksum:
            raise ValueError(f"Invalid input checksum: {name}")

    metadata = json.loads((REFERENCE / "frozen_inputs.json").read_text())
    for item in metadata["inputs"]:
        content = gzip.decompress((ROOT / item["path"]).read_bytes())
        if hashlib.sha256(content).hexdigest() != item["unpacked_sha256"]:
            raise ValueError(f"Invalid extracted OOH file: {item['path']}")
        target = ROOT / item["destination"]
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(content)

    onet = ROOT / "analysis/onet"
    derived = onet / "data/derived"
    derived.mkdir(parents=True, exist_ok=True)
    for name in ("onet_measurement_panel.rds", "onet_skillscape_vocabulary.csv"):
        shutil.copyfile(REFERENCE / name, derived / name)
    with tarfile.open(REFERENCE / "onet_education.tar.gz") as education:
        education.extractall(onet / "data/raw/onet", filter="data")
    (onet / "output/tables/baseline_status").mkdir(parents=True, exist_ok=True)
    (ROOT / "output/loess_check").mkdir(parents=True, exist_ok=True)
    print(f"Verified and staged {len(manifest)} deposited files.")


def main():
    argparse.ArgumentParser(description=__doc__).parse_args()
    prepare()


if __name__ == "__main__":
    main()
