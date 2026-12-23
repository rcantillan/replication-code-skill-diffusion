#!/usr/bin/env python3
"""Standalone runner for the Fleishman-anchored LLM ensemble classification.

Run from analysis/ooh/editorial_skills/:

    python run_llm_ensemble.py

Smoke-test on a handful of constructs first (recommended -- confirms Ollama,
the models, and JSON parsing all work before committing to the full run):

    python run_llm_ensemble.py --limit 5

Full options:

    python run_llm_ensemble.py \\
        --worksheet output/15_label_classification_worksheet.csv \\
        --out-dir output \\
        --models gemma3:12b,mistral-nemo:12b,qwen3:14b \\
        --runs 10 --temperature 0.7 --host http://localhost:11434

Requires the models already pulled (`ollama list` to check; `ollama pull
<model>` if missing) and `ollama serve` running. The full run is
117 constructs x 3 models x 10 runs = 3,510 calls to a 12-14B local model;
budget real wall-clock time for this (easily an hour or more depending on
hardware) and feel free to leave it running -- Ctrl-C and rerunning the same
command resumes from whatever is already written to
output/31c_llm_ensemble_votes_raw.csv rather than starting over.
"""
from __future__ import annotations

import argparse
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent / "src"))
from ooh_skills.llm_ensemble import (  # noqa: E402
    DEFAULT_HOST, DEFAULT_MODELS, DEFAULT_RUNS, DEFAULT_TEMPERATURE, classify)


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--worksheet", type=Path,
                     default=Path("output/15_label_classification_worksheet.csv"))
    ap.add_argument("--out-dir", type=Path, default=Path("output"))
    ap.add_argument("--models", default=",".join(DEFAULT_MODELS))
    ap.add_argument("--runs", type=int, default=DEFAULT_RUNS)
    ap.add_argument("--temperature", type=float, default=DEFAULT_TEMPERATURE)
    ap.add_argument("--host", default=DEFAULT_HOST)
    ap.add_argument("--base-seed", type=int, default=20260901)
    ap.add_argument("--sleep-s", type=float, default=0.0,
                     help="pausa entre llamadas si el servidor local se satura")
    ap.add_argument("--limit", type=int, default=None,
                     help="procesar solo los primeros N constructos (smoke test)")
    a = ap.parse_args()
    models = tuple(m.strip() for m in a.models.split(",") if m.strip())
    print(f"modelos: {models} | runs/modelo: {a.runs} | temp: {a.temperature}")
    if not a.worksheet.exists():
        raise SystemExit(
            f"No existe {a.worksheet}. Descomprime la hoja de clasificación "
            f"depositada en data/reference/15_label_classification_worksheet.csv.gz "
            f"e indica la ruta del CSV con --worksheet.")
    classify(a.worksheet, a.out_dir, models, a.runs, a.temperature,
             a.host, a.base_seed, a.sleep_s, a.limit)


if __name__ == "__main__":
    main()
