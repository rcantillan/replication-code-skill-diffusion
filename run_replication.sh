#!/usr/bin/env bash
set -euo pipefail
repo="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
if [[ "${1:-}" == "--setup" ]]; then
  shift
  manager="$(command -v mamba || command -v conda || true)"
  if [[ -z "$manager" ]]; then
    printf 'Install Miniforge or activate the environment in environment.yml.\n' >&2
    exit 2
  fi
  environment="$repo/.environment"
  if [[ ! -s "$environment/conda-meta/history" ]]; then
    "$manager" env create --yes --prefix "$environment" --file "$repo/environment.yml"
  fi
  exec "$manager" run --prefix "$environment" python3 "$repo/python/00_run_pipeline.py" "$@"
fi
exec python3 "$repo/python/00_run_pipeline.py" "$@"
