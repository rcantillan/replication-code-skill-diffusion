# OOH domain classification

The [classification prompt](src/ooh_skills/llm_ensemble.py#L64) combines a Fleishman-informed rubric with each canonical skill label and up to three pre-2016 BLS descriptions. The [ensemble runner](run_llm_ensemble.py) aggregates repeated classifications from three Ollama models. The [finalization script](finalize_classification.py) applies the two documented author overrides.

The default replication uses the deposited domain labels. The following audit rebuilds them from the 3,510 deposited votes with Python 3.11 or later. Run it from the repository root once the classification inputs are available in `data/reference/`.

```sh
repo_root="$PWD"
audit_dir=$(mktemp -d "${TMPDIR:-/tmp}/ooh-classification-audit.XXXXXX")
(
  cd "$audit_dir"
  mkdir output
  gzip -dc "$repo_root/data/reference/15_label_classification_worksheet.csv.gz" \
    > output/15_label_classification_worksheet.csv
  gzip -dc "$repo_root/data/reference/31c_llm_ensemble_votes_raw.csv.gz" \
    > output/31c_llm_ensemble_votes_raw.csv
  python3 "$repo_root/analysis/ooh/editorial_skills/run_llm_ensemble.py"
  python3 "$repo_root/analysis/ooh/editorial_skills/finalize_classification.py"
)
printf '%s\n' "$audit_dir/output/32_domain_consensus.csv"
```

The audit writes `output/32_domain_consensus.csv` inside its own directory. The expected result is 117 labels, with 86 socio-cognitive and 31 sensory-physical. The vote replay makes no Ollama calls.

For a fresh model run, create a separate audit directory and unpack only the worksheet. Start Ollama with `gemma3:12b`, `mistral-nemo:12b`, and `qwen3:14b` available, then run the same two Python commands. A fresh model run can produce different votes.
