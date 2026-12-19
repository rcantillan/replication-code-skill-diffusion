#!/usr/bin/env python3
"""Verify the data deposit and stage OOH and O*NET observations."""
import argparse
import gzip
import hashlib
import json
from pathlib import Path
import shutil
import tarfile
import zipfile

ROOT = Path(__file__).resolve().parents[1]
REFERENCE = ROOT / "data/reference"
ARCHIVE = "replication-data-v28.zip"


def digest(path):
    with path.open("rb") as handle:
        return hashlib.file_digest(handle, "sha256").hexdigest()


def prepare(bundle):
    manifest = json.loads((ROOT / "input_manifest.json").read_text())
    with zipfile.ZipFile(bundle) as archive:
        names = archive.namelist()
        if set(names) != set(manifest) or len(names) != len(manifest):
            raise ValueError("The input ZIP has a different file list from input_manifest.json.")
        for name, checksum in manifest.items():
            target = ROOT / name
            if target.is_file() and digest(target) == checksum:
                continue
            target.parent.mkdir(parents=True, exist_ok=True)
            temporary = target.with_name(target.name + ".part")
            try:
                with archive.open(name) as source, temporary.open("wb") as output:
                    shutil.copyfileobj(source, output)
                if digest(temporary) != checksum:
                    raise ValueError(f"Invalid input checksum: {name}")
                temporary.replace(target)
            finally:
                temporary.unlink(missing_ok=True)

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
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("bundle", type=Path)
    prepare(parser.parse_args().bundle)


if __name__ == "__main__":
    main()
