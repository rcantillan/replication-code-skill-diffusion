"""Build the analysis-ready panel of canonical constructs.

Three corrections separate the raw parse from a panel that can carry an
inference about diffusion.

Harmonisation collapses editorial renames, without which a style-guide change
registers as an abandonment and an adoption in the same profile.

Editorial gating evaluates transitions only between genuinely distinct
editions. An archived snapshot byte-identical to the previous year is not a
fresh opportunity to observe change. Gating removes opportunities rather than
events, so it bites on rates rather than counts.

Entry handling records the labels present in a profile's first observed edition
as an entry state. They arrived with the profile and were not adopted.
"""

from __future__ import annotations

from collections import Counter, defaultdict
from pathlib import Path

from .io import join_key, read_csv, require_join, write_csv, write_json


def run(pairs_path: Path, out_dir: Path, synonyms_path: Path | None = None,
        versions_path: Path | None = None, splits_path: Path | None = None,
        page_status_path: Path | None = None,
        min_appearances: int = 10, baseline: int = 2015, outcome: int = 2024,
        gating: bool = True) -> dict:
    pairs = read_csv(pairs_path)

    canon: dict[str, str] = {}
    if synonyms_path and synonyms_path.exists():
        canon = {r["label_key"]: r["canonical_key"] for r in read_csv(synonyms_path)}

    # An approved split maps (label, profile) to a sub-construct.
    split_of: dict[tuple[str, str], str] = {}
    if splits_path and splits_path.exists():
        for r in read_csv(splits_path):
            if r.get("approved", "").strip().lower() in {"1", "true", "yes", "si"}:
                split_of[(r["canonical_label"], r["profile_id"])] = r["new_label"]

    version_of: dict[tuple[str, int], str] = {}
    gate_source = "none"
    if gating and page_status_path and page_status_path.exists():
        status = [r for r in read_csv(page_status_path) if r.get("parsed") == "1"]
        version_of = {
            (join_key(r["profile_id"]), int(r["year"])):
                r["important_qualities_hash"]
            for r in status if r.get("important_qualities_hash")
        }
        gate_source = "important_qualities_hash"
    elif gating and versions_path and versions_path.exists():
        for r in read_csv(versions_path):
            version_of[(join_key(r["profile_id"]), int(r["target_year"]))] = \
                r.get("editorial_version_number", "")
        gate_source = "broad_core_editorial_version"
    if version_of:
        share = require_join(
            {(join_key(r["profile_id"]), int(r["year"])) for r in pairs},
            set(version_of), "panel de rotulos x auditoria de versiones", floor=0.98)
        print(f"union con versiones editoriales: {share:.1%}")

    freq_raw = Counter(r["label_key"] for r in pairs)
    present: dict[tuple[str, int], set[str]] = defaultdict(set)
    descriptions: dict[str, list[str]] = defaultdict(list)
    baseline_descriptions: dict[str, list[str]] = defaultdict(list)
    for r in pairs:
        if freq_raw[r["label_key"]] < min_appearances:
            continue
        lab = canon.get(r["label_key"], r["label_key"])
        lab = split_of.get((lab, r["profile_id"]), lab)
        present[(r["profile_id"], int(r["year"]))].add(lab)
        descriptions[lab].append(r["description"])
        if int(r["year"]) <= baseline:
            baseline_descriptions[lab].append(r["description"])

    vocab = sorted({l for labs in present.values() for l in labs})
    profiles = sorted({p for p, _ in present})
    years = sorted({y for _, y in present})
    print(f"perfiles {len(profiles)} | años {years[0]}-{years[-1]} "
          f"| constructos canonicos {len(vocab)}")

    write_csv(out_dir / "12_canonical_panel.csv",
              [{"profile_id": p, "year": y, "canonical_label": lab, "present": 1}
               for (p, y), labs in sorted(present.items()) for lab in sorted(labs)])

    years_by_profile = defaultdict(list)
    for p, y in present:
        years_by_profile[p].append(y)

    events, n_gated = [], 0
    for p, ys in years_by_profile.items():
        ys = sorted(ys)
        if version_of:
            kept, previous_version = [], None
            for y in ys:
                v = version_of.get((join_key(p), y))
                # A-B-A is three genuine editorial states.  Only consecutive
                # copies are gated; a returning version remains a new change.
                if v is None or v != previous_version:
                    kept.append(y)
                    previous_version = v
                else:
                    n_gated += 1
            ys = kept
        for a, b in zip(ys, ys[1:]):
            for lab in sorted(present[(p, b)] - present[(p, a)]):
                events.append({"profile_id": p, "from_year": a, "to_year": b,
                               "canonical_label": lab, "event": "adoption"})
            for lab in sorted(present[(p, a)] - present[(p, b)]):
                events.append({"profile_id": p, "from_year": a, "to_year": b,
                               "canonical_label": lab, "event": "abandonment"})
        if ys:
            for lab in sorted(present[(p, ys[0])]):
                events.append({"profile_id": p, "from_year": "", "to_year": ys[0],
                               "canonical_label": lab, "event": "entry_state"})
    write_csv(out_dir / "13_transitions.csv", events,
              ["profile_id", "from_year", "to_year", "canonical_label", "event"])

    counts = Counter(e["event"] for e in events)
    print(f"adopciones {counts['adoption']} | abandonos {counts['abandonment']} "
          f"| estados de entrada {counts['entry_state']}")
    if version_of:
        print(f"años descartados por no ser edicion distinta: {n_gated}")

    eligible = [p for p in profiles
                if (p, baseline) in present and (p, outcome) in present]
    endpoint = []
    for p in eligible:
        for lab in vocab:
            p0 = int(lab in present[(p, baseline)])
            p1 = int(lab in present[(p, outcome)])
            endpoint.append({"profile_id": p, "canonical_label": lab,
                             f"present_{baseline}": p0, f"present_{outcome}": p1,
                             "transition": "adoption" if (p1 and not p0)
                             else "abandonment" if (p0 and not p1)
                             else "persistent" if p0 else "absent"})
    write_csv(out_dir / "14_endpoint_states.csv", endpoint)
    ad = sum(1 for r in endpoint if r["transition"] == "adoption")
    ab = sum(1 for r in endpoint if r["transition"] == "abandonment")
    print(f"endpoint {baseline}->{outcome}: {len(eligible)} perfiles "
          f"| adopciones {ad} | abandonos {ab}")

    prof_of = defaultdict(set)
    for (p, _), labs in present.items():
        for lab in labs:
            prof_of[lab].add(p)
    worksheet = []
    baseline_vocab = {lab for lab in vocab
                      if any(lab in present[(p, baseline)] for p in profiles)}
    for lab in sorted(baseline_vocab, key=lambda l: -len(descriptions[l])):
        ex = sorted(set(baseline_descriptions[lab]), key=len)
        picks = []
        if ex:
            picks = [ex[0], ex[len(ex) // 2], ex[-1]]
        worksheet.append({"canonical_label": lab, "n_appearances": len(descriptions[lab]),
                          "n_profiles": len(prof_of[lab]),
                          "example_description_1": (picks[0] if picks else "")[:500],
                          "example_description_2": (picks[1] if picks else "")[:500],
                          "example_description_3": (picks[2] if picks else "")[:500],
                          "domain": "", "confidence": "", "notes": ""})
    write_csv(out_dir / "15_label_classification_worksheet.csv", worksheet)

    meta = {"n_profiles": len(profiles), "n_canonical_labels": len(vocab),
            "years": [years[0], years[-1]], "gating_applied": bool(version_of),
            "gating_source": gate_source,
            "n_gated_out": n_gated, "min_appearances": min_appearances,
            "splits_applied": len(split_of),
            "baseline": baseline, "outcome": outcome,
            "n_adoptions": counts["adoption"], "n_abandonments": counts["abandonment"],
            "endpoint_profiles": len(eligible),
            "endpoint_adoptions": ad, "endpoint_abandonments": ab}
    write_json(out_dir / "16_panel_meta.json", meta)
    return meta
