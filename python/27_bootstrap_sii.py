#!/usr/bin/env python3
"""PDF protocol: complete endpoints, controls at means, Shapley and diagnostics.

The researcher runs this driver. Existing data, model fits and manuscript files
are read-only. All new results go into the dedicated pdf_protocol output folder.
"""
from __future__ import annotations
import argparse
import hashlib
import itertools
import json
import math
from pathlib import Path

import numpy as np

from lib.endpoint_data import read_csv, write_csv, entity_means
from lib.sii_models import (ROOT, DOMAINS, FLOWS, SCENARIOS, prepare, analyze,
                               link_matrices, slope_weights)

FEATURES = ('relatedness', 'symmetric_status', 'status_direction')


def shapley(values):
    """Exact three-feature Shapley contributions for any leading dimensions."""
    result = np.zeros(values.shape[:-1]+(3,))
    for feature in range(3):
        bit = 1 << feature
        for mask in range(8):
            if mask & bit:
                continue
            size = mask.bit_count()
            weight = math.factorial(size)*math.factorial(2-size)/math.factorial(3)
            result[..., feature] += weight*(values[..., mask|bit]-values[..., mask])
    if not np.allclose(result.sum(axis=-1), values[..., 7]-values[..., 0], atol=1e-10, rtol=0):
        raise ValueError('Shapley efficiency failed')
    return result


def protocol_extras(p, draws, seed):
    cells, ei, di, denom = (p[k] for k in ('cells','ei','di','denom'))
    n = len(p['entities'])
    states = np.array([[float(r[f'state_m{m}']) for m in range(8)] for r in cells])
    # Each coalition preserves requirement/flow event totals, including fixed
    # observed cells outside relational support. Validate independently of R.
    calibration = []
    for m in range(8):
        for state, flow in enumerate(FLOWS[:2]):
            use = p['initial']==state
            expected = states[use,m] if state==0 else 1-states[use,m]
            totals = np.bincount(p['ri'][use],weights=expected)
            observed = np.bincount(p['ri'][use],weights=(p['final'][use]!=state))
            error = float(np.max(abs(totals-observed)))
            if error>1e-6:
                raise ValueError(f'Coalition {m}/{flow} event totals changed')
            calibration.append(dict(mask=m,flow=flow,max_event_error=error))
    delta = states-p['initial'][:,None]
    means = np.stack([entity_means(z,ei,di,n,denom) for z in
                      (delta*(p['initial']==0)[:,None],delta*(p['initial']==1)[:,None],delta)],axis=2)
    orientation = np.array([1.,-1.])
    point = np.einsum('n,ndfm->dfm',slope_weights(p['rank']),means)*orientation[:,None,None]
    rng = np.random.default_rng(seed)
    groups = [np.flatnonzero(p['q']==k) for k in range(1,6)]
    weights = np.empty((draws,n))
    for b in range(draws):
        sample=np.concatenate([rng.choice(z,len(z),replace=True) for z in groups])
        weights[b]=slope_weights(p['rank'],np.bincount(sample,minlength=n))
    boot=np.einsum('bn,ndfm->bdfm',weights,means)*orientation[None,:,None,None]
    phi, boot_phi=shapley(point),shapley(boot)
    base_changes=np.einsum('n,ndfs->dfs',slope_weights(p['rank']),p['means'])*orientation[:,None,None]
    base_boot=np.einsum('bn,ndfs->bdfs',weights,p['means'])*orientation[None,:,None,None]
    bridge=point[...,0]-base_changes[...,0]
    boot_bridge=boot[...,0]-base_boot[...,0]
    residual=base_changes[...,-1]-point[...,7]
    boot_residual=base_boot[...,-1]-boot[...,7]
    if not np.allclose(base_changes[...,0]+bridge+phi.sum(axis=-1)+residual,
                       base_changes[...,-1],atol=1e-10,rtol=0):
        raise ValueError('Common + support bridge + Shapley + residual identity failed')
    if not np.allclose(base_boot[...,0]+boot_bridge+boot_phi.sum(axis=-1)+boot_residual,
                       base_boot[...,-1],atol=1e-10,rtol=0):
        raise ValueError('Bootstrap Shapley reconstruction failed')
    rows, orders = [], []
    for d,domain in enumerate(DOMAINS):
        for f,flow in enumerate(FLOWS):
            parts=[('common_reference',base_changes[d,f,0],base_boot[:,d,f,0]),
                   ('source_structure_support',bridge[d,f],boot_bridge[:,d,f])]
            parts += [(name,phi[d,f,i],boot_phi[:,d,f,i]) for i,name in enumerate(FEATURES)]
            parts += [('unreproduced',residual[d,f],boot_residual[:,d,f])]
            for name,value,distribution in parts:
                lo,hi=100*np.quantile(distribution,[.025,.975])
                rows.append(dict(domain=domain,flow=flow,component=name,
                    contribution_pp=100*value,ci_low_pp=lo,ci_high_pp=hi))
            for permutation in itertools.permutations(range(3)):
                mask=0
                for step,feature in enumerate(permutation):
                    new=mask|(1<<feature)
                    lo,hi=100*np.quantile(boot[:,d,f,new]-boot[:,d,f,mask],[.025,.975])
                    orders.append(dict(domain=domain,flow=flow,
                        order=' > '.join(FEATURES[k] for k in permutation),step=step+1,
                        feature=FEATURES[feature],contribution_pp=100*(point[d,f,new]-point[d,f,mask]),
                        ci_low_pp=lo,ci_high_pp=hi))
                    mask=new
    # Opportunities are measured directly, not inferred from the SII weights.
    opportunities, summaries = [], []
    for d,domain in enumerate(DOMAINS):
        prevalence=p['baseline'][:,d]
        for state,flow in enumerate(FLOWS[:2]):
            use=(di==d)&(p['initial']==state)
            risk=np.bincount(ei[use],minlength=n)
            full=states[use,7] if state==0 else 1-states[use,7]
            symmetric=states[use,3] if state==0 else 1-states[use,3]
            uplift=np.divide(np.bincount(ei[use],weights=full-symmetric,minlength=n),risk,
                             out=np.full(n,np.nan),where=risk>0)
            available=(1-prevalence) if state==0 else prevalence
            for j,e in enumerate(p['entities']):
                opportunities.append(dict(entity=e,domain=domain,flow=flow,rank=p['rank'][j],
                    quintile=int(p['q'][j]),initial_prevalence=prevalence[j],
                    available_fraction=available[j],eligible_requirements=int(risk[j]),
                    directional_rate_difference_pp=100*uplift[j] if np.isfinite(uplift[j]) else '',
                    directional_prevalence_difference_pp=100*uplift[j]*available[j] if risk[j]>0 else 0))
            good=np.isfinite(uplift)
            corr=float(np.corrcoef(available[good],uplift[good])[0,1]) if good.sum()>2 and np.std(available[good])>0 and np.std(uplift[good])>0 else ''
            for q in range(1,6):
                z=(p['q']==q)&good
                summaries.append(dict(domain=domain,flow=flow,quintile=q,entities=int(z.sum()),
                    mean_available_fraction=float(available[z].mean()) if z.any() else '',
                    mean_directional_rate_difference_pp=float(100*uplift[z].mean()) if z.any() else '',
                    availability_uplift_correlation=corr))
    return dict(shapley_contributions=rows,all_feature_orders=orders,
                coalition_calibration=calibration,opportunity_entities=opportunities,
                opportunity_summary=summaries)


def check_inventory(project):
    snapshot=project/'output/si/final/tables/05b_counterfactual_cells.csv'
    rows=read_csv(snapshot)
    p=prepare(rows,'ONET','A')
    if len(p['entities'])!=601 or not np.all(p['denom'].sum(axis=1)==160):
        raise SystemExit('Selected snapshot is not the manuscript inventory: expected 601 × 160.')
    print(f'Manuscript input snapshot confirmed: 601 O*NET occupations × 160 requirements.\n{project}',flush=True)


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--draws',type=int,default=1000)
    parser.add_argument('--seed',type=int,default=20261207)
    args=parser.parse_args()
    out=ROOT/'output/sii_decomposition/pdf_protocol'
    if args.draws < 1 or args.seed < 0:
        parser.error('Draws must be positive and seed must be nonnegative')
    panels=('A','B')
    check_inventory(ROOT)
    saved=read_csv(out/'endpoint_cells.csv')
    results={}
    for si,system in enumerate(('ONET','OOH')):
        for panel in panels:
            p=prepare(saved,system,panel,all_cells_common=True)
            if system=='ONET' and (len(p['entities'])!=601 or not np.all(p['denom'].sum(axis=1)==160)):
                raise ValueError('Reconstructed current endpoints differ from the validated manuscript inventory')
            links=link_matrices(out/'links'/f'{system}_{panel}_credits.csv',p)
            group=analyze(p,args.draws,args.seed+100*si,links)
            group.update(protocol_extras(p,args.draws,args.seed+100*si))
            for name,rows in group.items():
                results.setdefault(name,[]).extend([dict(system=system,panel=panel,**r) if 'system' not in r else r for r in rows])
            print(f'{system}/{panel}: {len(p["entities"])} entities; {args.draws} paired draws; ladder, flows and Shapley identities passed.',flush=True)
    tables=out/'tables'
    tables.mkdir(exist_ok=True)
    for name,rows in results.items():
        if rows:write_csv(tables/f'{name}.csv',rows)
    source=read_csv(out/'source_diagnostics.csv')
    for r in source:
        denominator=float(r['denominator'])
        r['share']=float(r['numerator'])/denominator if denominator else ''
    write_csv(tables/'source_diagnostics.csv',source)
    geometry=read_csv(out/'target_source_geometry.csv')
    geo={(r['system'],r['panel'],r['domain'],r['flow'],r['entity']):r for r in geometry}
    for row in results['opportunity_entities']:
        g=geo.get(tuple(row[k] for k in ('system','panel','domain','flow','entity')), {})
        for field in ('eligible_source_requirement_links','share_initial_holder_links_above_target',
                      'share_initial_holder_links_below_target','mean_abs_odd_log_hazard'):
            row[field]=g.get(field,'')
    write_csv(tables/'opportunity_entities.csv',results['opportunity_entities'])
    protocol=dict(input_project='.',draws=args.draws,seed=args.seed,panels=panels,
        controls='exact-sample design-column means',common_reference='all endpoint cells',
        shapley='all six orders of relatedness, even status, odd status; source/support bridge separate',
        threshold_aware_reference=False,models_refitted=False,
        inventory='601 O*NET occupations; 160 requirements each',
        support='observed states outside model support in fitted coalitions; full-cell common reference',
        uncertainty='paired target-entity bootstrap conditional on coefficients, ranks and calibrated allocations',
        source_diagnostics='conditional on model-supported events; no causal transfer claims')
    (out/'protocol.json').write_text(json.dumps(protocol,indent=2)+'\n')
    files=[out/'endpoint_cells.csv',out/'controls_at_means.csv',out/'links/input_fingerprints.csv',
           Path(__file__),ROOT/'R/26_calibrate_sii_allocations.R',ROOT/'python/lib/sii_models.py']
    (out/'manifest_pdf.json').write_text(json.dumps({str(f):hashlib.sha256(f.read_bytes()).hexdigest() for f in files},indent=2)+'\n')
    print(f"Finished: {out}", flush=True)


if __name__ == "__main__":
    main()
