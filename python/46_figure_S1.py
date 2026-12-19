#!/usr/bin/env python3
"""Export the fitted O*NET and OOH status PCA diagnostics to the SI."""

from __future__ import annotations

import csv
import os
from pathlib import Path

os.environ.setdefault("MPLCONFIGDIR", "/tmp/skill-diffusion-matplotlib")
import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt


ROOT = Path(__file__).resolve().parents[1]
FIGURES = ROOT / "output/figures"
TABLES = ROOT / "output/si/tables"
SPECS = (
    ("O*NET", ROOT / "analysis/onet/data/derived/status_baseline_pca_loadings.csv",
     ROOT / "analysis/onet/data/derived/occ_status_baseline_year.csv",
     {"log_wage_real": "Real wage", "log_edu": "Required education",
      "prestige": "Occupational prestige"}, "soc_code", "#0072B2"),
    ("OOH", ROOT / "analysis/ooh/data/derived/ooh_longitudinal/11_status_pca_loadings.csv",
     ROOT / "analysis/ooh/data/derived/ooh_longitudinal/12_first_measurement_status.csv",
     {"log_real_pay": "Real pay", "log_education": "Entry education",
      "prestige": "Occupational prestige"}, "profile_id", "#E65C00"),
)


def read_csv(path: Path) -> list[dict[str, str]]:
    with path.open(newline="", encoding="utf-8") as handle:
        return list(csv.DictReader(handle))


def main() -> None:
    FIGURES.mkdir(parents=True, exist_ok=True)
    TABLES.mkdir(parents=True, exist_ok=True)
    summary: list[dict[str, str | int | float]] = []
    panels = []
    for system, loading_path, status_path, names, unit, color in SPECS:
        loadings = read_csv(loading_path)
        status = read_csv(status_path)
        if {row["variable"] for row in loadings} != set(names):
            raise ValueError(f"Unexpected PCA components in {loading_path}")
        if len(loadings) != 3:
            raise ValueError(f"Expected three PCA inputs for {system}")
        complete = [row for row in status if row["complete"].upper() == "TRUE"]
        if not complete or any(not row["status_pc1"] for row in complete):
            raise ValueError(f"No fitted complete-case PC1 scores for {system}")
        variance = float(loadings[0]["variance_explained_pc1"])
        if not 0 < variance < 1 or any(
            abs(float(row["variance_explained_pc1"]) - variance) > 1e-10
            for row in loadings
        ):
            raise ValueError(f"Inconsistent PC1 variance for {system}")
        ordered = [next(row for row in loadings if row["variable"] == name)
                   for name in names]
        if any(float(row["loading_pc1"]) <= 0 for row in ordered):
            raise ValueError(f"PC1 orientation is not positive for {system}")
        n_units = len({row[unit] for row in complete})
        for row in ordered:
            summary.append({
                "system": system, "variable": row["variable"],
                "label": names[row["variable"]],
                "loading_pc1": float(row["loading_pc1"]),
                "variance_explained_pc1": variance,
                "complete_measurements": len(complete),
                "distinct_units": n_units,
            })
        panels.append((system, ordered, names, variance, len(complete),
                       n_units, color))

    with (TABLES / "status_pca_summary.csv").open(
        "w", newline="", encoding="utf-8"
    ) as handle:
        writer = csv.DictWriter(handle, fieldnames=list(summary[0]))
        writer.writeheader()
        writer.writerows(summary)

    plt.rcParams.update({
        "font.family": "Liberation Sans", "font.size": 9,
        "pdf.fonttype": 42, "savefig.facecolor": "white",
    })
    fig, axes = plt.subplots(2, 1, figsize=(7.1, 4.25), sharex=True)
    for letter, ax, panel in zip("AB", axes, panels):
        system, rows, names, variance, n, n_units, color = panel
        labels = [names[row["variable"]] for row in rows]
        values = [float(row["loading_pc1"]) for row in rows]
        bars = ax.barh(range(3), values, height=0.53, color=color, alpha=1.0)
        ax.set_yticks(range(3), labels=labels)
        ax.invert_yaxis()
        ax.set_xlim(0, 0.72)
        ax.set_xticks([0, 0.2, 0.4, 0.6])
        ax.xaxis.grid(True, color="#E4E8EA", linewidth=0.6)
        ax.set_axisbelow(True)
        ax.spines[["top", "right", "left"]].set_visible(False)
        ax.spines["bottom"].set_color("#75838C")
        ax.tick_params(axis="y", length=0, pad=6)
        ax.tick_params(axis="x", length=3, color="#75838C")
        ax.set_title(f"{letter}   {system}", loc="left", fontweight="bold",
                     fontsize=10, pad=10)
        ax.text(0.99, 1.11, f"PC1 variance: {variance:.1%}   ·   "
                f"{n:,} complete {'occupation-years' if system == 'O*NET' else 'profiles'}",
                transform=ax.transAxes, ha="right", fontsize=8,
                color="#5E6E78")
        for bar, value in zip(bars, values):
            ax.text(value + 0.014, bar.get_y() + bar.get_height() / 2,
                    f"{value:.3f}", va="center", fontsize=8.2,
                    color="#263943")
    fig.supxlabel("PC1 loading", y=0.015, fontsize=9)
    fig.subplots_adjust(left=0.24, right=0.94, top=0.87, bottom=0.12,
                        hspace=0.68)
    for suffix in ("pdf", "png"):
        fig.savefig(FIGURES / f"figure_S1.{suffix}", dpi=350,
                    metadata={"Creator": "render_si_status_pca.py"})
    plt.close(fig)

    print("Rendered O*NET and OOH status PCA diagnostics for SI")


if __name__ == "__main__":
    main()
