# Data sources

Stage 01 verifies the 41 files in the companion `replication-data-v28.zip` against [input_manifest.json](../input_manifest.json) and restores them to the paths below. The public sources in this guide provide the underlying records and documentation. The companion ZIP supplies the study's fixed versions.

## Source records

| Input | Deposited files and use | Original source |
|---|---|---|
| O*NET ratings and education | `data/reference/onet_measurement_panel.rds` contains dated Importance ratings from 51 releases (15.1–31.0), after schema harmonization and removal of repeatedly published copies of the same dated rating. `onet_skillscape_vocabulary.csv` records 161 element IDs for 160 requirement labels. `onet_education.tar.gz` contains the original education text tables. The annual analysis covers 2010–2024. | [O*NET Database Releases Archive](https://www.onetcenter.org/db_releases.html). Exact release URLs, text-directory names, and ZIP hashes are in `data/reference/onet_releases.csv`. |
| Occupational codes and measurement updates | `analysis/onet/data/crosswalk/` contains the 2010-to-2019 O*NET-SOC and 2010-to-2018 BLS SOC crosswalks. `analysis/onet/data/reference/Longitudinal_Data_Updates_2026-08.xlsx` supports the update-date audit. | [O*NET-SOC Taxonomy](https://www.onetcenter.org/taxonomy.html), [BLS SOC crosswalks](https://www.bls.gov/soc/2018/crosswalks.htm), and the longitudinal workbook linked on the [O*NET release archive](https://www.onetcenter.org/db_releases.html). |
| BLS median wages and CPI-U | `analysis/onet/data/reference/` contains normalized national annual median wages for 2003–2024 and monthly CPI-U through August 2026. Stage 10 uses May CPI to express the wages in August 2026 dollars. The analytic wage series starts in 2010. | [BLS OEWS national tables](https://www.bls.gov/oes/tables.htm) and [CPI-U, all items, U.S. city average, unadjusted (CUUR0000SA0)](https://data.bls.gov/timeseries/CUUR0000SA0). |
| Occupational Outlook Handbook | `data/reference/ooh_archived_pages.csv` records 4,931 selected HTML captures across the 2012–2026 target waves, with replay URLs and hashes. The deposit includes the page parse status, extracted label–description pairs, and archived tabs and table cells for pay and education. | [BLS Occupational Outlook Handbook](https://www.bls.gov/ooh/) and the [Wayback Machine](https://web.archive.org/). See the [OOH acquisition guide](OOH_ARCHIVE.md). |
| Occupational prestige | `data/reference/siops/` contains the fixed ISCO-08 SIOPS recode, SOC–ISCO crosswalk, and occupation-level mappings. Scores average distinct linked ISCO codes within a SOC and distinct linked SOCs within an OOH profile. The source ledger `source.json` gives workbook versions, exact URLs and hashes. | Treiman's SIOPS scale, Ganzeboom's ISCO-08 recode as distributed by [ISCogen](https://github.com/benjann/iscogen), and the [BLS/SOCPC SOC–ISCO crosswalk](https://www.bls.gov/soc/isco_soc_crosswalk.xls). |

## Study decisions and verification files

The deposit preserves the fixed O*NET domain key (`onet_domain_labels_frozen.csv`), the approved OOH splits and synonym map, and the OOH classification worksheet, ensemble votes, and final consensus labels. These files carry the decisions from the original coding and adjudication into the analysis. `figure1_examples.csv` records the fixed comparison selections used in Figure 1. Stage 01 also restores seven CSVs under `data/validation/` for comparison with regenerated results.

## Rebuild from public source files

Run these commands from the repository root with the software environment active. If you installed it with the launcher, activate it with `conda activate "$PWD/.environment"`.

**O*NET.** Download and verify the archived source releases, then rebuild the dated ratings panel and vocabulary. With the ZIP beside the launcher, run:

```sh
python3 python/acquisition/04_fetch_onet_releases.py
Rscript --vanilla R/acquisition/05_build_onet_measurement_panel.R
```

Use `--data-bundle` on the Python script for a ZIP elsewhere. For a local copy of the original releases, pass `--archive-dir /path/to/releases --cached-only`. Extracted ratings and education tables go to `output/source_audit/onet/releases/`. The panel and vocabulary go to `output/source_audit/onet/measurements/`.

**OEWS.** Download the national workbook for each May release from the BLS tables page. Put the 2010–2024 workbooks in `analysis/onet/data/raw/bls/` with names of the form `national_MYYYY_dl.xlsx`. Once stage 01 has staged the crosswalk and CPI series, [stage 10](../R/10_onet_wages.R) can normalize the downloaded workbooks. The default run uses the deposited normalized series when the complete workbook set is unavailable. The 2003–2009 records are retained in the deposit for source coverage.

## Attribution

O*NET data are from the U.S. Department of Labor, Employment and Training Administration. The dated panel and harmonization are adaptations of those data. The Resource Center specifies the license terms for the database. [O*NET Database license](https://www.onetcenter.org/license_db.html).

The U.S. Bureau of Labor Statistics publishes the OOH, OEWS and CPI series. The Internet Archive hosts the historical OOH captures. [OOH source and reuse terms](https://www.bls.gov/ooh/about/disclaimer.htm).
