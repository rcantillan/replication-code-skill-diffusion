#!/usr/bin/env bash
# Shared launcher. Usually started through run_main.sh or run_si.sh.
#
#   ./run_replication.sh main    main-text analysis (stages 01–31)
#   ./run_replication.sh si      SI Appendix (stages 01–48; reuses finished stages)
#   ./run_replication.sh data    analysis samples only (stages 01–13)
#   ./run_replication.sh check   software and script checks, no analysis
#   ./run_replication.sh clean   delete every generated file (keeps data and .environment)
set -euo pipefail
repo="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"

case "${1:-}" in
  main) args=(--through main) ;;
  si) args=(--through all) ;;
  data) args=(--through data) ;;
  check) args=(--check) ;;
  clean)
    cd "$repo"
    rm -rf output analysis/onet/data/derived analysis/onet/data/raw/onet \
      analysis/onet/output analysis/ooh/data/derived analysis/ooh/output \
      analysis/ooh/editorial_skills/output
    printf 'Removed all generated files. Input data and .environment are kept.\n'
    exit 0
    ;;
  *)
    printf 'Usage: %s main|si|data|check|clean\n' "$0" >&2
    exit 2
    ;;
esac

manager="$(command -v mamba || command -v conda || true)"
if [[ -z "$manager" ]]; then
  # No conda: use whatever python3 is on the PATH, e.g. an activated environment.
  exec python3 "$repo/python/00_run_pipeline.py" "${args[@]}"
fi

environment="$repo/.environment"
if [[ ! -s "$environment/conda-meta/history" ]]; then
  printf 'Creating the software environment in %s (first run only).\n' "$environment"
  "$manager" env create --yes --prefix "$environment" --file "$repo/environment.yml"
fi
exec "$manager" run --prefix "$environment" python3 "$repo/python/00_run_pipeline.py" "${args[@]}"
