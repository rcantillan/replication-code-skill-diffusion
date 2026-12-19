#!/usr/bin/env bash
# Reproduce the SI Appendix (stages 01–48). Stages already finished by
# run_main.sh are reused; otherwise the main analysis runs first.
exec "$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)/run_replication.sh" si
