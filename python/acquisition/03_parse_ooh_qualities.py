#!/usr/bin/env python3
"""Run the original Important Qualities extractor on an OOH HTML directory."""
import argparse
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from lib.ooh_skills.parse import run


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--html-dir", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, required=True)
    parser.add_argument("--min-coverage", type=float, default=.98)
    args = parser.parse_args()
    if not 0 <= args.min_coverage <= 1:
        parser.error("--min-coverage must be between 0 and 1")
    report = run(args.html_dir, args.output_dir, args.min_coverage)
    print(f"Parsed {report['n_pages_parsed']} of {report['n_pages']} OOH pages.")


if __name__ == "__main__":
    main()
