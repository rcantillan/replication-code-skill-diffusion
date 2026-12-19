# Polarizing Skill Renewal — replication code

Code to reproduce the empirical tables and figures in the manuscript, from the fixed input data to the publication outputs. The analysis uses two measurement systems: O\*NET occupational ratings (2010–2024) and the skill requirements listed in the Occupational Outlook Handbook (OOH, 2012–2026).

## Requirements

- Linux with [Miniforge](https://github.com/conda-forge/miniforge) (or any `conda`/`mamba`). The launcher builds the R 4.5 and Python 3.13 environment from [environment.yml](environment.yml).
- Several hours of compute time, tens of gigabytes of free disk space, and preferably 32 GB of RAM or more with swap. The full O\*NET risk sets contain more than 30 million occupation–skill dyads.

## Quick start

```sh
git clone https://github.com/rcantillan/replication-code-skill-diffusion.git
cd replication-code-skill-diffusion
./run_replication.sh --setup
```

This creates the Conda environment in `.environment/`, checks the input files against [input_manifest.json](input_manifest.json), and runs all 48 stages in order.

### Options

| Option | Effect |
|---|---|
| `--setup` | Create the environment if needed and run inside it. Must come first. |
| `--through data` | Stop after building and checking the analysis samples (stages 01–13). |
| `--through main` | Stop after the main paper results (stages 01–31). |
| `--check` | Check the software and the syntax of all scripts without running the analysis. |

If the environment is already active (`conda activate "$PWD/.environment"`), you can omit `--setup`.

### Resuming and rerunning

Each completed stage leaves a marker in `output/.replication/`, so an interrupted run resumes from the first unfinished stage. The runner also records hashes of the code and the input data. If either changes, it stops instead of mixing old and new results. To run again from scratch, delete `output/` or use a fresh clone.

## Outputs

| Location | Contents |
|---|---|
| `output/tables/` | Publication tables (CSV) |
| `output/figures/` | Figures (PDF and PNG) |
| `output/.replication/` | One log per stage |

The [stage and output map](docs/EXECUTION_ORDER.md) lists which stage produces each table and figure.

## Data

The fixed versions of all inputs used in the paper are included in the repository: 41 files (about 50 MB) under `data/` and `analysis/`, each checked against [input_manifest.json](input_manifest.json) at the start of a run. They comprise:

- O\*NET Importance ratings from 51 releases and the education tables
- OOH archived pages, extracted skill qualities, and pay and education fields
- Coding and harmonization decisions (domain labels, synonym map, classification and consensus labels)
- BLS wages, CPI-U, occupational crosswalks, and SIOPS prestige scores

The [data guide](docs/DATA_SOURCES.md) describes each file, its original public source, and how to rebuild the O\*NET and wage inputs from those sources.

### Source acquisition (optional)

The original collection scripts are included but are not needed for replication:

- [R/acquisition/02_download_ooh_full_corpus.R](R/acquisition/02_download_ooh_full_corpus.R) retrieves the OOH pages from the Wayback Machine.
- [python/acquisition/03_parse_ooh_qualities.py](python/acquisition/03_parse_ooh_qualities.py) extracts the "Important Qualities" sections.
- [python/acquisition/04_fetch_onet_releases.py](python/acquisition/04_fetch_onet_releases.py) and [R/acquisition/05_build_onet_measurement_panel.R](R/acquisition/05_build_onet_measurement_panel.R) download the O\*NET releases and rebuild the ratings panel.

They write to `output/source_audit/`. See the [OOH acquisition guide](docs/OOH_ARCHIVE.md) for details.

## Repository layout

```
run_replication.sh      launcher
environment.yml         software environment
input_manifest.json     SHA-256 hashes of the 41 input files
data/reference/         fixed inputs (O*NET panel, OOH extractions, coding decisions, prestige)
data/validation/        reference results used by the runner's numerical checks
analysis/               additional inputs (crosswalks, wages, CPI, OOH splits); outputs are written here too
R/, python/             48 numbered stages (the two-digit prefix is the run order)
R/lib/, python/lib/     shared functions
*/acquisition/          optional source collection scripts
docs/                   data guide, stage map, OOH guide, verification record
```

## Verification

The [verification record](docs/VERIFICATION.md) documents the tested software versions, the samples each stage was tested on, and the numerical tolerances checked by the runner.
