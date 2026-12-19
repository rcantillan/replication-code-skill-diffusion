# Occupational Outlook Handbook acquisition

The [original downloader](../R/acquisition/02_download_ooh_full_corpus.R) discovers the profile inventory for each target year from archived OOH A–Z indexes. For each URL, it queries the Wayback CDX index for successful HTML captures, collapses repeated digests, and selects the capture nearest July 1 within 366 days. If two captures are equally close, it selects the earlier one. The workflow records target year and capture date separately.

## Retrieve the captures used in the paper

Run from the repository root with the replication environment active. Keep the companion ZIP beside the launcher or pass `--data-bundle /path/to/replication-data-v28.zip` to the first command.

```sh
python3 python/acquisition/01_fetch_ooh_snapshots.py
Rscript --vanilla R/acquisition/02_download_ooh_full_corpus.R \
  --reparse-only --snapshots=output/source_audit/ooh/verified_snapshots.csv
python3 python/acquisition/03_parse_ooh_qualities.py \
  --html-dir output/source_audit/ooh/html \
  --output-dir output/source_audit/ooh/qualities
```

The first script uses the exact replay URLs and SHA-256 checksums from `data/reference/ooh_archived_pages.csv` inside the ZIP. It reuses local HTML when the checksum matches. `--cached-only` lists and checks only captures already in the work directory's `html/` folder. For a small trial, pass `--year 2015 --limit 10` and use a fresh `--work-dir`. Give that same work directory to the R script and point the Python parser to its `html/` folder.

The R script writes the structured tables to `output/source_audit/ooh/tables/`, including `04_tabs.csv` and `07_table_cells.csv` used for the pay and education inputs. The Python script writes page status, section hashes, and ordered label–description pairs under `output/source_audit/ooh/qualities/`. The main analysis maps these labels using the fixed coding and harmonization decisions from the deposit.

## Repeat the historical search

The downloader can rediscover the annual inventories and select from captures available at the time of the new request. For the full set of target waves, run:

```sh
Rscript --vanilla R/acquisition/02_download_ooh_full_corpus.R \
  --work-dir=output/source_audit/ooh_rediscovered \
  --years=2012,2013,2014,2015,2016,2017,2018,2019,2020,2021,2022,2023,2024,2025,2026
python3 python/acquisition/03_parse_ooh_qualities.py \
  --html-dir output/source_audit/ooh_rediscovered/html \
  --output-dir output/source_audit/ooh_rediscovered/qualities
```

For a live pilot, add `--max-profiles=5` and select a single target year. Archive availability can change. The recorded replay URLs identify the study's captures, and the frozen extractions in the companion ZIP allow the main analysis to run offline.

## Editorial observations

For each profile, the analysis counts the first usable *Important Qualities* section and each subsequent usable section with a new hash relative to its predecessor. Canonical labels determine skill presence, so a prose edit can add an editorial observation without adding or removing a skill. The endpoint analysis uses the first and last observations of profiles with at least two distinct editorial measurements.
