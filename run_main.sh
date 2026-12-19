#!/usr/bin/env bash
# Reproduce the main-text tables and figures (stages 01–31).
exec "$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)/run_replication.sh" main
