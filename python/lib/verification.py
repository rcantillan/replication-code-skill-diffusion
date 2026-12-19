#!/usr/bin/env python3
"""Integrity checks on the regenerated outputs.

These checks confirm that every stage produced complete, usable output. They do
not compare the results with stored values: every number comes from the run.
"""
import csv
import math
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def read(relative):
    path = ROOT / relative
    if not path.is_file():
        raise FileNotFoundError(f"Missing output: {relative}")
    with path.open(newline="") as handle:
        rows = list(csv.DictReader(handle))
    if not rows:
        raise ValueError(f"Empty output: {relative}")
    return rows


def finite(rows, columns, label):
    for row in rows:
        for column in columns:
            if not math.isfinite(float(row[column])):
                raise ValueError(f"{label}: non-finite {column} in {row}")


def verify_figure(name):
    with (ROOT / "output/figures" / f"{name}.pdf").open("rb") as handle:
        if handle.read(5) != b"%PDF-":
            raise ValueError(f"Invalid generated PDF: {name}")


def verify_data():
    records = read("output/si/tables/01_riskset_accounting.csv")
    flows = {(r["system"], r["flow"]) for r in records}
    if len(flows) != 4 or len(records) != 4:
        raise ValueError(f"Expected four risk sets, found {sorted(flows)}")
    for r in records:
        if int(r["relational_rows"]) <= 0 or int(r["unique_events"]) <= 0:
            raise ValueError(f"Empty risk set: {r['system']} {r['flow']}")
        print(f"{r['system']} {r['flow']}: {int(r['relational_rows']):,} triads, "
              f"{int(r['unique_target_requirement_transitions']):,} target–skill cells, "
              f"{int(r['unique_events']):,} skills adopted or abandoned")
    print("The four risk sets are complete.")


def verify_main():
    read("output/tables/table_1.csv")
    coefficients = read("output/status_0_100/tables/coefficients.csv")
    unconverged = {(r["system"], r["flow"], r["panel"]) for r in coefficients if r["converged"] != "TRUE"}
    if unconverged:
        raise ValueError(f"Models did not converge: {sorted(unconverged)}")
    finite(coefficients, ("estimate", "se"), "coefficients")
    sii = "output/sii_decomposition/pdf_protocol/tables/"
    finite(read(sii + "metrics.csv"), ("change_pp", "ci_low_pp", "ci_high_pp"), "SII metrics")
    finite(read(sii + "shapley_contributions.csv"), ("contribution_pp", "ci_low_pp", "ci_high_pp"), "Shapley")
    finite(read("output/tables/figure_S3.csv"), ("change_pp", "ci_low_pp", "ci_high_pp"), "paired SII")
    for name in ("figure_1", "figure_2", "figure_3"):
        verify_figure(name)
    print("Main analysis outputs are complete; all models converged.")


def verify_si():
    folders = "output/inference_refresh/"
    read(folders + "covariance/tables/covariance_summary.csv")
    finite(read(folders + "positive_score/tables/status_coefficients.csv"),
           ("estimate", "se"), "alternative variance estimators")
    for name in ("figure_S1", "figure_S2"):
        verify_figure(name)
    for number in range(1, 18):
        read(f"output/tables/table_S{number:02}.csv")
    print("All SI Appendix displays are present and complete.")
