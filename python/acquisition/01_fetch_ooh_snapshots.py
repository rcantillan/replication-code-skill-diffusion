#!/usr/bin/env python3
"""Retrieve or validate the exact Wayback HTML snapshots in the data deposit."""
import argparse
import csv
from pathlib import Path
import sys
import time

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from lib.source_downloads import acquire, source_list


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--data-bundle", type=Path, default=Path("replication-data-v28.zip"))
    parser.add_argument("--work-dir", type=Path, default=Path("output/source_audit/ooh"))
    parser.add_argument("--year", type=int, help="Select one target wave")
    parser.add_argument("--limit", type=int, help="Cap the selected snapshots for a pilot")
    parser.add_argument("--cached-only", action="store_true", help="Use only HTML already present in WORK_DIR/html")
    args = parser.parse_args()
    if args.limit is not None and args.limit < 1:
        parser.error("--limit must be positive")

    html = args.work_dir / "html"
    rows = source_list("ooh_archived_pages.csv", args.data_bundle)
    selected = [r for r in rows if args.year is None or int(r["year"]) == args.year]
    if args.cached_only:
        selected = [r for r in selected if (html / r["filename"]).is_file()]
    matched = len(selected)
    if args.limit is not None:
        selected = selected[:args.limit]
    if not selected:
        raise SystemExit("No OOH snapshots match this selection.")

    for entry in selected:
        filename = entry["filename"]
        if Path(filename).name != filename:
            raise ValueError(f"Invalid HTML filename: {filename}")
        if acquire(entry["url"], html / filename, entry["sha256"],
                   allow_download=not args.cached_only, try_trailing_newline=True):
            time.sleep(1)

    manifest = args.work_dir / "verified_snapshots.csv"
    with manifest.open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(selected[0]))
        writer.writeheader()
        writer.writerows(selected)
    print(f"Verified {len(selected)} of {matched} matching OOH snapshots. Wrote {manifest}.")


if __name__ == "__main__":
    main()
