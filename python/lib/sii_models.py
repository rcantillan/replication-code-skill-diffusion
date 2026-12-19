#!/usr/bin/env python3
"""SII scenario accounting and conditional paired entity bootstrap."""
from __future__ import annotations

from pathlib import Path

import numpy as np

from lib.endpoint_data import read_csv, load_system, entity_means

ROOT = Path(__file__).resolve().parents[2]
SCENARIOS = ('common', 'relatedness', 'symmetric', 'directional', 'observed')
COMPONENTS = ('common_reference', 'relatedness_controls_opportunities',
              'symmetric_status', 'status_direction', 'unreproduced')
FLOWS = ('adoption', 'abandonment', 'net')
DOMAINS = ('Cognitive', 'Physical')


def fixed_ranks(status):
    """Equal-entity ridit ranks; equal statuses receive the same midrank."""
    _, inverse, counts = np.unique(status, return_inverse=True, return_counts=True)
    return (np.cumsum(counts) - counts / 2)[inverse] / len(status)


def slope_weights(rank, multiplicity=None):
    """OLS/WLS slope weights with intercept, on FIXED baseline ranks."""
    w = np.ones(len(rank)) if multiplicity is None else np.asarray(multiplicity)
    centered = rank - np.average(rank, weights=w)
    denominator = np.dot(w, centered ** 2)
    if denominator <= 0:
        raise ValueError('No rank variation in resample')
    return w * centered / denominator


def common_on_support(initial, final, ri, modeled, n_requirements):
    """Uniform per requirement/flow on identical model support; freeze others."""
    expected = final.astype(float).copy()
    for state in (0, 1):
        use = modeled & (initial == state)
        risk = np.bincount(ri[use], minlength=n_requirements)
        events = np.bincount(ri[use], weights=(initial[use] != final[use]),
                             minlength=n_requirements)
        rate = np.divide(events, risk, out=np.zeros(n_requirements), where=risk > 0)
        expected[use] = rate[ri[use]] if state == 0 else 1 - rate[ri[use]]
    return expected


def components(changes):
    return np.concatenate((changes[..., :1], np.diff(changes, axis=-1)), axis=-1)


def prepare(rows, system, panel, all_cells_common=False):
    selected = [dict(r, panel='A') for r in rows if r['panel'] == panel]
    (cells, entities, requirements, ei, ri, di, initial, final,
     _, denom, meta, _) = load_system(selected, system)
    modeled = np.array([r['modeled'] == 'TRUE' for r in cells])
    score = {}
    for r in cells:
        s = float(r['status_pc1'])
        if not np.isfinite(s) or (r['entity'] in score and score[r['entity']] != s):
            raise ValueError('Invalid/inconsistent initial status')
        score[r['entity']] = s
    rank = fixed_ranks(np.array([score[e] for e in entities]))
    q = np.array([meta[e][0] for e in entities])
    states = np.column_stack((
        common_on_support(initial, final, ri, np.ones(len(cells), bool) if all_cells_common else modeled,
                          len(requirements)),
        [float(r['state_distance']) for r in cells],
        [float(r['state_symmetric']) for r in cells],
        [float(r['state_full']) for r in cells], final))
    if not np.isfinite(states).all() or np.any((states < 0) | (states > 1)):
        raise ValueError('Invalid endpoint states')
    calibration = []
    for s, scenario in enumerate(SCENARIOS):
        for state, flow in enumerate(FLOWS[:2]):
            use = initial == state
            observed = np.bincount(ri[use], weights=(final[use] != state), minlength=len(requirements))
            probability = states[use, s] if state == 0 else 1 - states[use, s]
            expected = np.bincount(ri[use], weights=probability, minlength=len(requirements))
            if not np.allclose(observed, expected, atol=1e-6, rtol=0):
                raise ValueError(f'Event-total calibration failed: {system}/{panel}/{scenario}/{flow}')
            for k, req in enumerate(requirements):
                calibration.append(dict(system=system, panel=panel, scenario=scenario,
                    flow=flow, requirement=req, observed_events=observed[k],
                    expected_events=expected[k], error=expected[k]-observed[k]))
    # n entities x 2 domains x 3 flows x 5 scenarios; abandonment is negative.
    delta = states - initial[:, None]
    adoption = delta * (initial == 0)[:, None]
    abandonment = delta * (initial == 1)[:, None]
    means = np.stack([entity_means(z, ei, di, len(entities), denom)
                      for z in (adoption, abandonment, delta)], axis=2)
    baseline = entity_means(initial[:, None], ei, di, len(entities), denom)[:, :, 0]
    unrestricted = common_on_support(initial, final, ri, np.ones(len(cells), bool), len(requirements))
    unrestricted_delta = entity_means((unrestricted-initial)[:, None], ei, di, len(entities), denom)[:, :, 0]
    return dict(cells=cells, entities=entities, ei=ei, di=di, ri=ri, initial=initial,
                final=final, denom=denom, rank=rank, q=q, score=score, means=means,
                baseline=baseline, unrestricted_delta=unrestricted_delta,
                calibration=calibration, modeled=modeled)


def link_matrices(path, prepared):
    """Compact probability credits into entity matrices for paired inference."""
    rows = read_csv(path)
    emap = {e: i for i, e in enumerate(prepared['entities'])}
    matrices = {}
    totals = np.zeros((len(emap), 2, 2, 2))  # entity, domain, flow, symmetric/full
    for r in rows:
        e = emap[r['entity']]
        d = DOMAINS.index(r['domain'])
        f = FLOWS.index(r['flow'])
        symmetric, full = float(r['credit_symmetric']), float(r['credit_full'])
        totals[e, d, f] += [symmetric, full]
        sign = 1 if f == 0 else -1
        difference = sign * (full-symmetric) / prepared['denom'][e, d]
        target_decile = min(10, int(prepared['rank'][e] * 10) + 1)
        keys = [('gap_bin', r['gap_bin'], ''),
                ('decile_pair', r['source_decile'], str(target_decile))]
        for kind, source, target in keys:
            key = (d, f, kind, source, target)
            matrices.setdefault(key, np.zeros(len(emap)))[e] += difference
    # Verify EACH entity's full and symmetric source credits, not only net totals.
    expected = prepared['means'][:, :, :2, 2:4].copy()
    fixed = np.zeros_like(expected)
    for i, r in enumerate(prepared['cells']):
        if r['modeled'] == 'TRUE':
            continue
        e, d = prepared['ei'][i], prepared['di'][i]
        f = 0 if prepared['initial'][i] == 0 else 1
        fixed[e, d, f, :] += ((prepared['final'][i]-prepared['initial'][i]) /
                              prepared['denom'][e, d])
    signed = totals / prepared['denom'][:, :, None, None]
    signed[:, :, 1] *= -1
    if not np.allclose(signed + fixed, expected, atol=1e-9, rtol=0):
        raise ValueError('Source credits do not reproduce saved entity probabilities')
    for d in range(2):
        for f in range(2):
            for kind in ('gap_bin', 'decile_pair'):
                z = sum((v for k, v in matrices.items() if k[:3] == (d, f, kind)),
                        np.zeros(len(emap)))
                if not np.allclose(z, expected[:, d, f, 1]-expected[:, d, f, 0], atol=1e-9, rtol=0):
                    raise ValueError('Directional link contrast does not add up')
    return matrices


def analyze(prepared, draws, seed, links=None):
    rank, q, means = (prepared[k] for k in ('rank', 'q', 'means'))
    orient = np.array([1., -1.])
    linear = slope_weights(rank)
    point = np.einsum('n,ndfs->dfs', linear, means) * orient[:, None, None]
    parts = components(point)
    base = np.einsum('n,nd->d', linear, prepared['baseline']) * orient
    groups = [np.flatnonzero(q == k) for k in range(1, 6)]
    if any(len(z) == 0 for z in groups):
        raise ValueError('Missing initial-status quintile')
    rng = np.random.default_rng(seed)
    boot_weights = np.empty((draws, len(rank)))
    for draw in range(draws):
        sample = np.concatenate([rng.choice(z, len(z), replace=True) for z in groups])
        boot_weights[draw] = slope_weights(rank, np.bincount(sample, minlength=len(rank)))
    boot = np.einsum('bn,ndfs->bdfs', boot_weights, means) * orient[None, :, None, None]
    boot_parts = components(boot)
    for a in (parts, boot_parts):
        if not np.allclose(a.sum(axis=-1), (point if a.ndim == 3 else boot)[..., -1], atol=1e-10):
            raise ValueError('Ladder identity failed')
        if not np.allclose(a[..., 0, :] + a[..., 1, :], a[..., 2, :], atol=1e-10):
            raise ValueError('Flow identity failed')
    metrics, contributions, sensitivity, link_results = [], [], [], []
    for d, domain in enumerate(DOMAINS):
        for f, flow in enumerate(FLOWS):
            for s, scenario in enumerate(SCENARIOS):
                lo, hi = 100*np.quantile(boot[:, d, f, s], [.025, .975])
                metrics.append(dict(domain=domain, flow=flow, scenario=scenario,
                    initial_sii_pp=100*base[d], change_pp=100*point[d, f, s],
                    final_sii_pp=100*(base[d]+point[d, f, s]) if flow == 'net' else '',
                    ci_low_pp=lo, ci_high_pp=hi))
                lo, hi = 100*np.quantile(boot_parts[:, d, f, s], [.025, .975])
                contributions.append(dict(domain=domain, flow=flow, component=COMPONENTS[s],
                    contribution_pp=100*parts[d, f, s], ci_low_pp=lo, ci_high_pp=hi))
        qweight = (q == 5)/np.sum(q == 5) - (q == 1)/np.sum(q == 1)
        qpoint = np.einsum('n,ns->s', qweight, means[:, d, 2]) * orient[d]
        for s, scenario in enumerate(SCENARIOS):
            sensitivity.append(dict(domain=domain, metric='Q5_Q1', scenario=scenario, change_pp=100*qpoint[s]))
        # Different support is explicit, not silently folded into relatedness.
        u = prepared['unrestricted_delta'][:, d]
        sensitivity.append(dict(domain=domain, metric='SII_unrestricted_common', scenario='common',
                                change_pp=100*orient[d]*np.dot(linear, u)))
    if links:
        for (d, f, kind, source, target), vector in sorted(links.items()):
            distribution = 100*orient[d]*(boot_weights @ vector)
            lo, hi = np.quantile(distribution, [.025, .975])
            link_results.append(dict(domain=DOMAINS[d], flow=FLOWS[f], grouping=kind,
                source_group=source, target_decile=target,
                contribution_pp=100*orient[d]*np.dot(linear, vector), ci_low_pp=lo, ci_high_pp=hi))
    members = [dict(entity=e, status=prepared['score'][e], rank=rank[i],
        quintile=q[i], decile=min(10, int(rank[i]*10)+1), slope_weight=linear[i],
        cognitive_denominator=prepared['denom'][i, 0], physical_denominator=prepared['denom'][i, 1])
        for i, e in enumerate(prepared['entities'])]
    bootstrap = [dict(draw=b+1, domain=domain, component=component,
                     contribution_pp=100*boot_parts[b, d, 2, c])
                 for b in range(draws) for d, domain in enumerate(DOMAINS)
                 for c, component in enumerate(COMPONENTS)]
    audit = [dict(domain=domain, ladder_error=float(abs(parts[d, 2].sum()-point[d, 2, -1])),
        flow_error=float(np.max(abs(parts[d, 0]+parts[d, 1]-parts[d, 2]))),
        bootstrap_ladder_max_error=float(np.max(abs(boot_parts[:, d, 2].sum(axis=-1)-boot[:, d, 2, -1]))))
        for d, domain in enumerate(DOMAINS)]
    return dict(metrics=metrics, contributions=contributions, sensitivity=sensitivity,
                link_contributions=link_results, entity_ranks=members,
                bootstrap_components=bootstrap, identity_audit=audit,
                calibration=prepared['calibration'])


