#!/usr/bin/env python3
"""Rebuild canonical OOH observations using the frozen measurement decisions."""
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MODULE = ROOT / 'analysis/ooh/editorial_skills'
from lib.ooh_skills import panel

if __name__ == '__main__':
    out = MODULE / 'output'
    panel.run(out / '01_quality_label_pairs.csv', out,
              synonyms_path=out / '07_synonym_map_approved.csv',
              page_status_path=out / '00_page_parse_status.csv',
              splits_path=MODULE / 'config/split_decisions.csv')
