#!/usr/bin/env python3
"""Local-linear LOESS on exact frequency-compressed individual outcomes."""
import csv
import math
from pathlib import Path
import numpy as np
ROOT=Path(__file__).resolve().parents[1]
DEST=ROOT/'output/loess_check'
def read(path):
    with path.open() as f:return list(csv.DictReader(f))
def smooth(x,n,events,grid,span):
    order=np.argsort(x);x,n,events=x[order],n[order],events[order]
    cumulative=np.r_[0,np.cumsum(n)]
    required=math.ceil(span*n.sum())
    out=[]; support=[]
    for center in grid:
        lo=0.;hi=max(abs(x[0]-center),abs(x[-1]-center))+1e-8
        for _ in range(42):
            h=(lo+hi)/2
            left=np.searchsorted(x,center-h,'left');right=np.searchsorted(x,center+h,'right')
            if cumulative[right]-cumulative[left]>=required:hi=h
            else:lo=h
        h=max(hi*(1+1e-9),1e-8)
        left=np.searchsorted(x,center-h,'left');right=np.searchsorted(x,center+h,'right')
        delta=(x[left:right]-center)/h
        kernel=(1-np.minimum(np.abs(delta),1)**3)**3
        weights=kernel*n[left:right]; weighted_events=kernel*events[left:right]
        s0=weights.sum();s1=weights@delta;s2=weights@(delta*delta)
        b0=weighted_events.sum();b1=weighted_events@delta
        determinant=s0*s2-s1*s1
        val=(b0*s2-b1*s1)/determinant if determinant>1e-12 else b0/s0
        out.append(val);support.append((h,float(cumulative[right]-cumulative[left])))
    return np.array(out),support

def main():
    DEST.mkdir(parents=True, exist_ok=True)
    bins = read(ROOT / "output/status_0_100/tables/descriptive_bins.csv")
    curves = []
    for system in ("ONET", "OOH"):
        for flow in ("adoption", "abandonment"):
            dyads = read(DEST / f"{system.lower()}_{flow}_dyads.csv")
            for domain in ("Cognitive", "Physical"):
                selected = [row for row in dyads if row["domain"] == domain]
                x, n, events = (np.array([float(row[k]) for row in selected])
                                for k in ("x", "n", "events"))
                expected = [row for row in bins
                            if (row["system"], row["flow"], row["domain"]) == (system, flow, domain)]
                if (int(n.sum()) != sum(int(row["opportunities"]) for row in expected)
                        or int(events.sum()) != sum(int(row["events"]) for row in expected)):
                    raise ValueError(f"LOESS and figure bin counts differ: {system}/{flow}/{domain}")
                centers = [float(row["gap"]) for row in expected if row["displayed"] == "TRUE"]
                grid = np.linspace(min(centers), max(centers), 101)
                fitted, support = smooth(x, n, events, grid, .75)
                for gap, rate, (bandwidth, mass) in zip(grid, fitted, support):
                    curves.append(dict(kind="gap", system=system, flow=flow, domain=domain,
                                       span=.75, x=gap, y=rate, bandwidth=bandwidth,
                                       neighborhood_observations=mass))
    with (DEST / "curves_same_bins.csv").open("w", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(curves[0]))
        writer.writeheader()
        writer.writerows(curves)
    print("Computed span .75 gap curves with the published denominators.")


if __name__ == "__main__":
    main()
