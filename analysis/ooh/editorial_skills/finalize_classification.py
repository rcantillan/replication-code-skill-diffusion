#!/usr/bin/env python3
"""Write the Fleishman-ensemble classification and two author overrides
to output/32_domain_consensus.csv, the domain input to the OOH risk sets.

The old file is backed up, never silently discarded.

Run from analysis/ooh/editorial_skills/:

    python finalize_classification.py
"""
from __future__ import annotations

import csv
import shutil
from pathlib import Path

SRC = Path("output/32c_llm_ensemble_consensus.csv")
DEST = Path("output/32_domain_consensus.csv")
BACKUP = Path("output/32_domain_consensus_pre_fleishman_backup.csv")

# canonical_label -> (domain, reason). Both decided by Roberto after reading
# the actual BLS example text (see 15_label_classification_worksheet.csv):
# "discipline" appears only in physical-practice/appearance contexts in this
# corpus (musicians' rehearsal regimens; models' diet/exercise/grooming
# upkeep); "style" (single profile, "Models") is basic knowledge of styling
# plus "move gracefully" -- judged physical on balance given the profile it
# describes. "observational skills" was left as the ensemble's Cognitive
# call: 2 of its 3 calibration examples are evaluative/systemic judgement,
# not sensory detection, so the construct did not get overridden.
OVERRIDES = {
    "discipline": (
        "Physical",
        "BLS text ties this construct to sustained physical practice and "
        "bodily upkeep in every occurrence (musicians'/composers' rehearsal "
        "regimen; models' diet, exercise, grooming), not to an intellectual "
        "or supervisory context. Manual override to Physical_Sensory_Motor."
    ),
    "style": (
        "Physical",
        "Single-profile construct (Models, n=15): 'basic knowledge of hair "
        "styling, makeup, and clothing... must be able to move gracefully "
        "and confidently.' Judged physical on balance given the profile's "
        "emphasis on embodied presentation. Manual override to "
        "Physical_Sensory_Motor."
    ),
}

FIELDS = ["canonical_label", "n_coders", "cognitive_votes", "physical_votes",
          "domain_score", "domain", "agreement", "unanimous", "mean_confidence",
          "requires_adjudication", "manual_override", "override_reason"]


def main() -> None:
    if not SRC.exists():
        raise SystemExit(f"No existe {SRC}. Corre run_llm_ensemble.py primero.")
    with SRC.open(encoding="utf-8-sig", newline="") as fh:
        rows = list(csv.DictReader(fh))
    if len(rows) != 117 or len({r["canonical_label"] for r in rows}) != 117:
        raise SystemExit(
            f"Se esperaban 117 constructos unicos, hay {len(rows)} filas / "
            f"{len({r['canonical_label'] for r in rows})} unicos.")

    out = []
    n_overridden = 0
    for r in rows:
        label = r["canonical_label"].strip()
        n_coders = int(r["n_coders"])
        cognitive = int(r["cognitive_votes"])
        physical = int(r["physical_votes"])
        domain = r["domain"]
        manual_override = 0
        override_reason = ""
        if label in OVERRIDES:
            domain, override_reason = OVERRIDES[label]
            manual_override = 1
            n_overridden += 1
        if domain not in ("Cognitive", "Physical") or not domain:
            raise SystemExit(
                f"Dominio invalido o vacio para '{label}': '{domain}'. "
                f"Resolvelo antes de congelar la clasificacion.")
        out.append({
            "canonical_label": label,
            "n_coders": n_coders,
            "cognitive_votes": cognitive,
            "physical_votes": physical,
            "domain_score": round((cognitive - physical) / n_coders, 4)
                             if n_coders else 0,
            "domain": domain,
            "agreement": 1,
            "unanimous": r["unanimous"],
            "mean_confidence": r["mean_intra_model_agreement"],
            "requires_adjudication": r["requires_adjudication"],
            "manual_override": manual_override,
            "override_reason": override_reason,
        })

    if DEST.exists() and not BACKUP.exists():
        shutil.copy(DEST, BACKUP)
        print(f"respaldo: {DEST} -> {BACKUP}")
    elif DEST.exists():
        print(f"aviso: {BACKUP} ya existe, no lo piso; {DEST} se sobreescribe igual")

    with DEST.open("w", encoding="utf-8", newline="") as fh:
        writer = csv.DictWriter(fh, fieldnames=FIELDS)
        writer.writeheader()
        writer.writerows(out)

    n_cog = sum(1 for r in out if r["domain"] == "Cognitive")
    n_phys = sum(1 for r in out if r["domain"] == "Physical")
    print(f"escrito: {DEST}")
    print(f"{n_cog} Cognitive | {n_phys} Physical | {n_overridden} overrides manuales")


if __name__ == "__main__":
    main()
