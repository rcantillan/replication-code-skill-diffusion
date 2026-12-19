# Polarizing Skill Renewal — replication code

This repository reproduces the empirical tables and figures in manuscript version 28.

## Run

1. Install [Miniforge](https://github.com/conda-forge/miniforge) on Linux.
2. Place the companion `replication-data-v28.zip` beside the launcher. Keep the ZIP intact.
3. From the repository root, run:

```sh
./run_replication.sh --setup
```

The launcher installs the software environment, verifies and unpacks the data, and runs the analysis. Completed stages are reused on subsequent runs. Use a clean copy to rerun after changing inputs, code, or software. The full O*NET risk sets contain over 30 million dyads. Allow several hours, tens of gigabytes of disk space, and preferably at least 32 GB of RAM with swap.

| Option | Purpose |
|---|---|
| `--input-bundle /path/to/replication-data-v28.zip` | Read the archive from a different location |
| `--through data` | Build and verify the analysis samples |
| `--through main` | Run through the main paper results |
| `--check` | Check dependencies and script syntax |

When combining options, place `--setup` first. With the environment already active, run `./run_replication.sh`.

## Data

The companion ZIP contains the fixed O*NET and Occupational Outlook Handbook (OOH) measurements, coding and harmonization decisions, and wage, CPI, crosswalk, and prestige inputs. The launcher uses the deposited versions for exact replication. The [data guide](docs/DATA_SOURCES.md) lists each input, the original source, and the applicable download or reconstruction steps.

The [original OOH scraper in R](R/acquisition/02_download_ooh_full_corpus.R) and the [Important Qualities extractor in Python](python/acquisition/03_parse_ooh_qualities.py) are included. The [OOH acquisition guide](docs/OOH_ARCHIVE.md) shows how to retrieve the recorded Wayback captures or repeat the historical search. Optional acquisition scripts write to `output/source_audit/`.

## Code and results

The prefixes on the 48 scripts in `R/` and `python/` give their shared execution order. The `lib/` folders contain shared functions, and the `acquisition/` folders contain the optional source routines.

The run writes publication tables as CSV under `output/tables/`, figures as PDF and PNG under `output/figures/`, and stage logs under `output/.replication/`. See the [stage and output map](docs/EXECUTION_ORDER.md) and the [verification record](docs/VERIFICATION.md).
