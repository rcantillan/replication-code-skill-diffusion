#!/usr/bin/env python3
"""Export supplementary tables as numeric CSV and verify final results."""
from collections import defaultdict
from pathlib import Path
import shutil

from lib.endpoint_data import read_csv, write_csv
from lib.verification import verify_main, verify_si

ROOT = Path(__file__).resolve().parents[1]
OUTPUT = ROOT / "output"
TABLES = OUTPUT / "tables"
SI = OUTPUT / "si/tables"
SLOPES = ("pc1_up:", "pc1_down:")


def table(number, rows):
    write_csv(TABLES / f"table_S{number:02}.csv", rows)


def status_units(row, factors, columns):
    converted = dict(row)
    if row["term"].startswith(SLOPES):
        factor = factors[row.get("system", "ONET")]
        for name in columns:
            if row[name] not in ("", "NA"):
                converted[name] = float(row[name]) / factor
    return converted


def differences(comparison, audit, keys, factors):
    groups = defaultdict(list)
    for row in comparison:
        groups[tuple(row[k] for k in keys)].append(status_units(row, factors, ("estimate_difference",)))
    values = []
    for entry in audit:
        terms = groups[tuple(entry[k] for k in keys)]
        row = dict(entry)
        for name, prefix in (("max_slope_change", SLOPES), ("max_indicator_change", "pc1_dummy:")):
            changes = [abs(float(r["estimate_difference"])) for r in terms
                       if r["term"].startswith(prefix) and r["estimate_difference"] not in ("", "NA")]
            row[name] = max(changes) if changes else ""
        values.append(row)
    return values


def main():
    for number, filename in ((1, "01_riskset_accounting"), (8, "07_rca_transition_concordance"),
                             (9, "12_rca_threshold_summary"), (15, "17_ooh_coding_agreement")):
        shutil.copyfile(SI / f"{filename}.csv", TABLES / f"table_S{number:02}.csv")
    scales = OUTPUT / "status_0_100/tables"
    factors = {s: float(read_csv(scales / f"{s.lower()}_scale.csv")[0]["multiplier"]) for s in ("ONET", "OOH")}
    fields = ("baseline_estimate", "baseline_se", "weighted_estimate", "weighted_se", "estimate_difference")
    weighted = []
    for row in read_csv(SI / "08_status_comparison.csv"):
        row = status_units(row, factors, fields)
        for name in ("baseline", "weighted"):
            estimate, se = float(row[f"{name}_estimate"]), float(row[f"{name}_se"])
            row[f"{name}_ci_low"] = estimate - 1.96 * se
            row[f"{name}_ci_high"] = estimate + 1.96 * se
        weighted.append(row)
    table(10, weighted)
    for number, name, audit, keys in (
        (11, "09_status_comparison", "09_network_distance_audit", ("flow", "panel")),
        (12, "11_status_comparison", "11_measurement_audit", ("system", "flow", "variant", "panel")),
    ):
        table(number, differences(read_csv(SI / f"{name}.csv"), read_csv(SI / f"{audit}.csv"), keys, factors))
    for number, file, prefix in ((13, "13_alternative_status_coefficients", "alt_up:"),
                                 (14, "16_cohort_coefficients", "pc1_up:")):
        rows = [status_units(row, factors, ("estimate", "se")) for row in read_csv(SI / f"{file}.csv")
                if row["panel"] == "A" and row["term"].startswith(prefix)]
        if number == 14:
            audit = {(r["system"], r["flow"], r["cohort"]): r for r in read_csv(SI / "16_cohort_audit.csv")
                     if r["panel"] == "A"}
            for row in rows:
                detail = audit[row["system"], row["flow"], row["variant"]]
                row["transitions"] = detail["transitions"]
                row["model_rows"] = detail["model_rows"]
        table(number, rows)
    temporal = OUTPUT / "remaining_measurement_checks/tables/directional_coefficient_comparison.csv"
    shutil.copyfile(temporal, TABLES / "table_S16.csv")
    inference = OUTPUT / "inference_refresh"
    shutil.copyfile(inference / "covariance/tables/covariance_summary.csv", TABLES / "table_S17.csv")
    shutil.copyfile(inference / "positive_score/tables/status_coefficients.csv",
                    TABLES / "alternative_variance_estimators.csv")
    verify_main()
    verify_si()


if __name__ == "__main__":
    main()
