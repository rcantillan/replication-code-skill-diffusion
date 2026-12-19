# Status-sorted diffusion widens skill divides — replication code

Replication code for *Status-sorted diffusion widens skill divides: As occupations change, socio-cognitive skills move up, sensory-physical ones move down*.

The paper asks whether U.S. occupations adopt and abandon socio-cognitive and sensory-physical skills differently depending on their status relative to the occupations that already hold them, and what that means for the skill divide between higher- and lower-status work. It uses two longitudinal sources: O\*NET (2010–2024) and the Occupational Outlook Handbook (OOH, 2012–2026). The code goes from the fixed input data to the tables, figures and numerical results in the main text and the SI Appendix:

- relational risk sets of source–target–skill triads (Table 1, Table S1; see [Risk sets](#risk-sets))
- directional gravity models with complementary log–log links, under source and target fixed effects (Figure 2, Tables S2–S4)
- slope index of inequality (SII) decompositions, counterfactual scenarios and Shapley contributions (Figure 3, Tables S5–S7)
- robustness checks and covariance diagnostics (Tables S8–S17)

## Requirements

- Linux with [Miniforge](https://github.com/conda-forge/miniforge) (or any `conda`/`mamba`). The launcher builds the R 4.5 and Python 3.13 environment from [environment.yml](environment.yml).
- Several hours of compute time, tens of gigabytes of free disk space, and preferably 32 GB of RAM or more with swap. The two O\*NET risk sets together hold about 31 million source–target–skill triads.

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

Where each display comes from:

| Paper display | Stages |
|---|---|
| Table 1, Tables S1–S4 | 12, 14–17, 30, 31, 48 |
| Figure 1 | 16, 22–24 |
| Figure 2 | 14–19, 25 |
| Figure 3, Tables S5–S7 | 21, 26–31 |
| Figures S1–S3 | 27, 31, 32, 46, 47 |
| Tables S8–S15 | 33–40, 48 |
| Tables S16–S17, alternative variance estimators | 41–45, 48 |

The [stage and output map](docs/EXECUTION_ORDER.md) lists every script, plus the seeds used for the bootstrap and the temporal domain maps.

## Risk sets

The models are fitted on source–target–skill triads. Each triad is a unique row: no source–target–skill combination appears twice. A triad compares a target occupation with a source that held the skill at its first observation, and its outcome is whether the target adopted (or abandoned) that skill. Sources and targets recur across triads: a source–target pair appears with each skill it is eligible for, and a target–skill cell appears with each eligible source. The events are the skills that targets adopted or abandoned, so one event is the outcome of every triad that shares its target and skill.

| Dataset | Flow | Triads | Source–target pairs | Target–skill cells at risk | Skills adopted or abandoned | Rate | Skills |
|---|---|---:|---:|---:|---:|---:|---:|
| O\*NET | Adoption | 16,562,966 | 421,726 | 57,681 | 9,576 | 16.6% | 160 |
| O\*NET | Abandonment | 14,485,275 | 421,728 | 49,199 | 9,738 | 19.8% | 160 |
| OOH | Adoption | 424,167 | 104,975 | 34,578 | 559 | 1.6% | 113 |
| OOH | Abandonment | 90,306 | 61,071 | 1,627 | 416 | 25.6% | 74 |

Triads are counted before model-specific exclusions (Table S2 gives the estimation samples). Rate is skills adopted or abandoned divided by target–skill cells at risk. The risk sets cover 668 O\*NET and 343 OOH targets. The skill-divide analysis (Figure 3) uses the 601 occupations and 339 profiles with observed initial status and skills in both domains, which record 18,296 adoptions and abandonments of classified skills (17,306 in O\*NET, 990 in OOH).

## Data

The fixed versions of all inputs used in the paper are included in the repository: 41 files (about 50 MB) under `data/` and `analysis/`, each checked against [input_manifest.json](input_manifest.json) at the start of a run. They comprise:

- O\*NET Importance ratings from 51 releases and the education tables
- OOH archived pages, extracted skill qualities, and pay and education fields
- Coding and harmonization decisions (domain labels, synonym map, classification and consensus labels)
- BLS wages, CPI-U, occupational crosswalks, and SIOPS prestige scores

Two inputs are study decisions, so the data include them as fixed files. The pipeline uses those files instead of regenerating them:

- **O\*NET skill domains.** The 100 socio-cognitive and 60 sensory-physical skills come from a Louvain partition of the initial specialization network. The original partition did not set a seed, so a fresh run need not reproduce the same community numbering. The fixed domain map is in `data/reference/onet_domain_labels_frozen.csv` (SI Appendix, Section A.2.2).
- **OOH skill domains.** The 117 canonical OOH skills were classified by an ensemble of three locally run LLMs, plus two documented manual decisions. The coding worksheet, raw responses and model votes are in `data/reference/` (files `15_`, `31c_` and `31d_`). `32c_llm_ensemble_consensus.csv.gz` holds the ensemble majority before manual review, and `32_domain_consensus.csv.gz` holds the final labels: 86 socio-cognitive and 31 sensory-physical. The pipeline does not call any language model (SI Appendix, Section D.2).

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
