#!/usr/bin/env python3
"""Compare regenerated numbers with the archived values for manuscript 28."""
import csv
import math
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def read(relative):
    with (ROOT / relative).open(newline="") as handle:
        return list(csv.DictReader(handle))


def compare(actual, expected, key, exact=(), numeric=(), absolute=1e-8, relative=1e-8):
    def index(rows):
        indexed = {tuple(row[k] for k in key): row for row in rows}
        if len(indexed) != len(rows):
            raise ValueError(f"Duplicate keys in {key}")
        return indexed

    a, e = index(actual), index(expected)
    if a.keys() != e.keys():
        raise ValueError(f"Unexpected keys for {key}: {sorted(a.keys() ^ e.keys())[:5]}")
    for k, row in a.items():
        for col in exact:
            if row[col] != e[k][col]:
                raise ValueError(f"{k}, {col}: {row[col]} differs from {e[k][col]}")
        for col in numeric:
            if not math.isclose(float(row[col]), float(e[k][col]), abs_tol=absolute, rel_tol=relative):
                raise ValueError(f"{k}, {col}: {row[col]} differs from {e[k][col]}")


def verify_data():
    records = read("output/si/tables/01_riskset_accounting.csv")
    actual = [dict(system=r["system"].replace("*", "").upper(), flow=r["flow"],
                   rows=r["relational_rows"], events=r["relational_events"],
                   sources=r["sources"], targets=r["targets"], skills=r["requirements"])
              for r in records]
    counts = ("rows", "events", "sources", "targets", "skills")
    compare(actual, read("data/validation/risksets.csv"), ("system", "flow"), exact=counts)
    print("The four reconstructed risk sets match the manuscript counts.")


def verify_main():
    compare(read("output/tables/table_1.csv"), read("data/validation/risksets.csv"),
            ("system", "flow"), exact=("rows", "events", "sources", "targets", "skills", "start_min", "end_max"))
    compare(read("output/status_0_100/tables/coefficients.csv"), read("data/validation/coefficients.csv"),
            ("system", "flow", "panel", "term"), exact=("n_observations", "converged"),
            numeric=("estimate", "se"), absolute=1e-5, relative=1e-5)
    sii = "output/sii_decomposition/pdf_protocol/tables/"
    compare(read(sii + "metrics.csv"), read("data/validation/sii_metrics.csv"),
            ("system", "panel", "domain", "flow", "scenario"),
            numeric=("initial_sii_pp", "change_pp", "ci_low_pp", "ci_high_pp"), absolute=1e-4)
    compare(read(sii + "shapley_contributions.csv"), read("data/validation/shapley.csv"),
            ("system", "panel", "domain", "flow", "component"),
            numeric=("contribution_pp", "ci_low_pp", "ci_high_pp"), absolute=1e-4)
    compare(read("output/tables/figure_S3.csv"), read("data/validation/paired_sii.csv"),
            ("system", "panel", "domain", "comparison"),
            numeric=("change_pp", "ci_low_pp", "ci_high_pp"), absolute=1e-4)
    for name in ("figure_1", "figure_2", "figure_3"):
        verify_figure(name)
    print("Main sample, coefficients, SII and Shapley intervals match within documented tolerances.")


def verify_figure(name):
    with (ROOT / "output/figures" / f"{name}.pdf").open("rb") as handle:
        if handle.read(5) != b"%PDF-":
            raise ValueError(f"Invalid generated PDF: {name}")


def verify_si():
    folders = "output/inference_refresh/"
    compare(read(folders + "covariance/tables/covariance_summary.csv"), read("data/validation/covariance.csv"),
            ("system", "flow", "panel"), exact=("n", "requirement_clusters", "negative_eigenvalues"),
            numeric=("relative_frobenius_repair",), absolute=1e-5)
    compare(read(folders + "positive_score/tables/status_coefficients.csv"), read("data/validation/positive_score.csv"),
            ("system", "flow", "panel", "term", "variant"), numeric=("estimate", "se", "ci_low", "ci_high"),
            absolute=1e-5, relative=1e-5)
    for name in ("figure_S1", "figure_S2"):
        verify_figure(name)
    for number in range(1, 18):
        if not read(f"output/tables/table_S{number:02}.csv"):
            raise ValueError(f"Table S{number} is empty")
    print("The covariance checks match and all manuscript displays are present.")


