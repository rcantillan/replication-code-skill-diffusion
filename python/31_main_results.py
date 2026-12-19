#!/usr/bin/env python3
"""Export the main numerical results and check the published values."""
from collections import Counter, defaultdict
from math import erfc, sqrt
from pathlib import Path
import shutil

import numpy as np

from lib.endpoint_data import read_csv, write_csv
from lib.verification import verify_main

ROOT = Path(__file__).resolve().parents[1]
OUTPUT = ROOT / "output"
TABLES = OUTPUT / "tables"
STATUS = OUTPUT / "status_0_100/tables"
SII = OUTPUT / "sii_decomposition/pdf_protocol/tables"
KEYS = ("system", "flow", "panel")


def model_tables():
    coefficients = read_csv(STATUS / "coefficients.csv")
    counts = Counter(tuple(r[k] for k in KEYS + ("n_observations",)) for r in coefficients)
    if len(counts) != 8 or any(r["converged"] != "TRUE" for r in coefficients):
        raise ValueError("Expected eight converged models.")
    write_csv(TABLES / "table_S02.csv",
              [dict(zip(KEYS + ("n_observations", "terms"), (*key, n))) for key, n in sorted(counts.items())])
    for number, flow in ((3, "adoption"), (4, "abandonment")):
        write_csv(TABLES / f"table_S{number:02}.csv", [r for r in coefficients if r["flow"] == flow])

    terms = {(r["system"], r["flow"], r["panel"], r["term"]): r for r in coefficients}
    tests = []
    for system, flow, panel, _ in sorted(counts):
        for domain in ("Cognitive", "Physical"):
            up, down, jump = (terms[system, flow, panel, f"pc1_{term}:domain{domain}"]
                              for term in ("up", "down", "dummy"))
            difference = float(up["estimate"]) - float(down["estimate"])
            bound = float(up["se"]) + float(down["se"])
            p_value = erfc(abs(difference / bound) / sqrt(2))
            crossing = -float(jump["estimate"]) / float(up["estimate"]) if float(up["estimate"]) else 0
            tests.append(dict(system=system, flow=flow, panel=panel, domain=domain,
                              slope_difference=difference, se_bound=bound, p_bound=p_value,
                              parity_shift=jump["estimate"], parity_shift_p=jump["p"],
                              positive_gap_crossing=crossing if crossing > 0 else ""))
    write_csv(TABLES / "slope_equality_and_parity.csv", tests)


def sii_tables():
    reported = ("common", "relatedness", "directional", "observed")
    data = [r for r in read_csv(SII / "metrics.csv") if r["scenario"] in reported]
    write_csv(TABLES / "table_S05.csv", [r for r in data if r["flow"] == "net"])
    write_csv(TABLES / "table_S06.csv", [r for r in data if r["flow"] != "net"])
    write_csv(TABLES / "table_S07.csv",
              [r for r in read_csv(SII / "shapley_contributions.csv")
               if r["flow"] == "net" and r["component"] in ("relatedness", "symmetric_status", "status_direction")])

    fields = ("system", "panel", "domain")
    draws = defaultdict(dict)
    for row in read_csv(SII / "bootstrap_components.csv"):
        key = tuple(row[field] for field in (*fields, "draw"))
        draws[key][row["component"]] = float(row["contribution_pp"])
    paired = defaultdict(list)
    for key, parts in draws.items():
        paired[(*key[:3], "relatedness")].append(parts["status_direction"] + parts["symmetric_status"])
        paired[(*key[:3], "observed")].append(-parts["unreproduced"])
    points = {tuple(r[f] for f in (*fields, "scenario")): float(r["change_pp"])
              for r in data if r["flow"] == "net"}
    pairs = []
    for key, values in sorted(paired.items()):
        group, other = key[:3], key[3]
        low, high = np.quantile(values, [.025, .975])
        pairs.append(dict(zip(fields, group), comparison=other,
                          change_pp=points[(*group, "directional")] - points[key],
                          ci_low_pp=low, ci_high_pp=high))
    write_csv(TABLES / "figure_S3.csv", pairs)


if __name__ == "__main__":
    model_tables()
    sii_tables()
    shutil.copyfile(OUTPUT / "profile_turnover_diagnostics/summary.csv", TABLES / "profile_renewal.csv")
    verify_main()
