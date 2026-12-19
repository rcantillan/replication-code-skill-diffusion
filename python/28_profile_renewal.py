#!/usr/bin/env python3
"""Compute the entity-level renewal in Figure 3A and Appendix F.1."""
from collections import defaultdict

import numpy as np

from lib.endpoint_data import ROOT, read_csv, write_csv


def main():
    source = ROOT / "output/si/final/tables/05b_counterfactual_cells.csv"
    out = ROOT / "output/profile_turnover_diagnostics"
    groups = defaultdict(list)
    for row in read_csv(source):
        if row["panel"] == "A":
            groups[row["system"], row["entity"]].append(row)
    entities = []
    for (system, entity), rows in sorted(groups.items()):
        skills = {r["requirement"] for r in rows}
        if len(skills) != len(rows) or any(r[f"present_{endpoint}"] not in ("0", "1")
                                           for r in rows for endpoint in ("start", "end")):
            raise ValueError(f"Invalid paired endpoint states for {system}/{entity}")
        start = {r["requirement"] for r in rows if r["present_start"] == "1"}
        end = {r["requirement"] for r in rows if r["present_end"] == "1"}
        union = len(start | end)
        if not union:
            raise ValueError(f"Empty initial and final inventory for {system}/{entity}")
        gains = len(end - start)
        losses = len(start - end)
        entities.append(dict(system=system, entity=entity, variant="all_native", domain="All",
                             available_requirements=len(skills), initial_present=len(start),
                             final_present=len(end), adoption=gains, abandonment=losses,
                             gross_change=gains + losses, jaccard_distance=(gains + losses) / union))
    summary = []
    for system in ("ONET", "OOH"):
        records = [r for r in entities if r["system"] == system]
        changed = [r for r in records if r["gross_change"]]
        summary.append(dict(system=system, entities=len(records), changed_entities=len(changed),
                            mean_jaccard_distance=np.mean([r["jaccard_distance"] for r in records]),
                            mean_events_among_changed=np.mean([r["gross_change"] for r in changed]),
                            events=sum(r["gross_change"] for r in records)))
    out.mkdir(parents=True, exist_ok=True)
    write_csv(out / "entity_metrics.csv", entities)
    write_csv(out / "summary.csv", summary)


if __name__ == "__main__":
    main()
