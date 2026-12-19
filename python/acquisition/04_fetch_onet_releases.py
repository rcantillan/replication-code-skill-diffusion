#!/usr/bin/env python3
"""Acquire the locked O*NET releases and extract the rating and education tables."""
import argparse
from pathlib import Path
import shutil
import sys
from zipfile import ZipFile

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from lib.source_downloads import acquire, source_list


def extract(archive_path, release_dir, version):
    required = {"Abilities.txt", "Knowledge.txt", "Work Activities.txt"}
    if version >= (30, 3):
        required.update(("Essential Skills.txt", "Transferable Skills.txt"))
    else:
        required.add("Skills.txt")
    education = {"Education.txt", "Education, Training, and Experience.txt"}
    with ZipFile(archive_path) as archive:
        members = {}
        for member in archive.infolist():
            name = Path(member.filename).name
            if not member.is_dir() and name in required | education:
                if name in members:
                    raise ValueError(f"Duplicate {name} in {archive_path}")
                members[name] = member
        if not required <= members.keys() or not education & members.keys():
            raise ValueError(f"Missing rating or education tables in {archive_path}")
        release_dir.mkdir(parents=True, exist_ok=True)
        for name, member in members.items():
            output = release_dir / name
            with archive.open(member) as source, output.open("wb") as dest:
                shutil.copyfileobj(source, dest)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--data-bundle", type=Path, default=Path("replication-data-v28.zip"))
    parser.add_argument("--work-dir", type=Path, default=Path("output/source_audit/onet"))
    parser.add_argument("--archive-dir", type=Path, help="Use ZIPs already saved in this directory")
    parser.add_argument("--cached-only", action="store_true", help="Require verified local ZIPs")
    args = parser.parse_args()
    archives = args.archive_dir or args.work_dir / "archives"
    rows = source_list("onet_releases.csv", args.data_bundle)
    for row in rows:
        path = archives / Path(row["zip_file"]).name
        acquire(row["source_url"], path, row["sha256"], allow_download=not args.cached_only)
        version = tuple(map(int, row["version"].split(".")))
        extract(path, args.work_dir / "releases" / row["text_directory"], version)
        print(f"Verified and extracted O*NET {row['version']}.", flush=True)


if __name__ == "__main__":
    main()
