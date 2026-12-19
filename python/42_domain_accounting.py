#!/usr/bin/env python3
"""Domain-specific endpoint accounting and conditional paired bootstrap.

Read saved endpoint cells; never refit, recalibrate, or modify Overleaf.
All probabilities remain fixed. One entity-resampling draw supplies both
domains, every scenario, both endpoints, and all four observed flows.
"""
from __future__ import annotations
import argparse
import csv
import hashlib
import json
import math
from collections import defaultdict
from pathlib import Path
import numpy as np

ROOT=Path(__file__).resolve().parents[1]
DOMAINS=('Cognitive','Physical')
SCENARIOS=('start','observed','full','symmetric','distance')
ORIENTATION=np.array([1.,-1.])

def read(path):
    with path.open(newline='') as f:return list(csv.DictReader(f))

def write(path,rows):
    if not rows:raise ValueError(f'No rows: {path}')
    with path.open('w',newline='') as f:
        w=csv.DictWriter(f,fieldnames=list(rows[0]));w.writeheader();w.writerows(rows)

def interval(values):return np.quantile(values,[.025,.975],axis=0)

def load_cells(path):
    # n, five state sums, adoption count, abandonment count, modeled count.
    sums=defaultdict(lambda:np.zeros(9));quintiles={};seen=set();raw={}
    with path.open(newline='') as f:
        reader=csv.DictReader(f)
        required={'system','panel','entity','requirement','domain','quintile',
                  'present_start','present_end','modeled'}|{'state_'+s for s in SCENARIOS}
        if not required<=set(reader.fieldnames):raise ValueError('Saved cells lack required columns')
        for row in reader:
            system,panel,entity,domain=(row[k] for k in ('system','panel','entity','domain'))
            if domain not in DOMAINS:raise ValueError(f'Unexpected domain: {domain}')
            key=(system,panel,entity,row['requirement'])
            if key in seen:raise ValueError(f'Duplicate endpoint cell: {key}')
            seen.add(key)
            original=(domain,row['present_start'],row['present_end'],row['quintile'])
            original_key=(system,entity,row['requirement'])
            if original_key in raw and raw[original_key]!=original:raise ValueError('Panels disagree on observed endpoints')
            raw[original_key]=original
            a,b=int(row['present_start']),int(row['present_end'])
            q=int(row['quintile']);qkey=(system,panel,entity)
            if qkey in quintiles and quintiles[qkey]!=q:raise ValueError('Inconsistent fixed quintile')
            quintiles[qkey]=q
            states=np.array([float(row['state_'+s]) for s in SCENARIOS])
            if not np.isfinite(states).all() or np.any((states< -1e-10)|(states>1+1e-10)):raise ValueError('Invalid state probabilities')
            if abs(states[0]-a)>1e-12 or abs(states[1]-b)>1e-12:raise ValueError('Saved states disagree with observed endpoints')
            sums[system,panel,entity,domain]+=np.r_[1,states,int(a==0 and b==1),int(a==1 and b==0),row['modeled']=='TRUE']
    groups={}
    for system,panel in sorted({(k[0],k[1]) for k in sums}):
        entities=sorted({k[2] for k in sums if k[:2]==(system,panel)})
        states=np.empty((len(entities),2,5));flows=np.empty((len(entities),2,2));coverage=[]
        q=np.array([quintiles[system,panel,e] for e in entities])
        for i,e in enumerate(entities):
            for d,domain in enumerate(DOMAINS):
                z=sums[system,panel,e,domain]
                if z[0]<=0:raise ValueError('Entity lacks a domain')
                states[i,d]=z[1:6]/z[0]
                flows[i,d]=[z[6]/z[0],-z[7]/z[0]]
                coverage.append(dict(system=system,panel=panel,entity=e,domain=domain,
                    quintile=int(q[i]),requirements=int(z[0]),modeled_cells=int(z[8])))
        if not np.allclose(states[:,:,1]-states[:,:,0],flows.sum(axis=2),atol=1e-12,rtol=0):raise ValueError('Entity flow identity failed')
        if set(q)!={1,2,3,4,5}:raise ValueError('Missing status quintile')
        groups[system,panel]=(entities,q,states,flows,coverage)
    if set(groups)!={('ONET','A'),('ONET','B'),('OOH','A'),('OOH','B')}:raise ValueError('Expected four system/panel groups')
    return groups

def analyze(groups,draws,seed):
    prevalence=[];contributions=[];metrics=[];contrasts=[];bootstrap=[];coverage=[];identities=[]
    for index,((system,panel),(entities,q,states,flows,cells)) in enumerate(sorted(groups.items())):
        ids=[np.flatnonzero(q==k) for k in range(1,6)]
        means=np.stack([states[z].mean(axis=0) for z in ids])
        gaps=(means[4]-means[0])*ORIENTATION[:,None]
        changes=gaps-gaps[:,[0]]
        parts=(flows[ids[4]].mean(axis=0)-flows[ids[0]].mean(axis=0))*ORIENTATION[:,None]
        assert np.allclose(parts.sum(axis=1),changes[:,1],atol=1e-12,rtol=0)
        rng=np.random.default_rng(seed+1000*(index+1))
        boot_means=np.empty((draws,5,2,5));boot_parts=np.empty((draws,2,2))
        for draw in range(draws):
            sampled=[rng.choice(z,size=len(z),replace=True) for z in ids]
            boot_means[draw]=np.stack([states[z].mean(axis=0) for z in sampled])
            boot_parts[draw]=(flows[sampled[4]].mean(axis=0)-flows[sampled[0]].mean(axis=0))*ORIENTATION[:,None]
        boot_gaps=(boot_means[:,4]-boot_means[:,0])*ORIENTATION[None,:,None]
        boot_changes=boot_gaps-boot_gaps[:,:,[0]]
        assert np.allclose(boot_parts.sum(axis=2),boot_changes[:,:,1],atol=1e-12,rtol=0)
        # Domain gaps add to the former cognitive-minus-physical balance gap.
        balance=states[:,0,:]-states[:,1,:]
        old_gap=balance[ids[4]].mean(axis=0)-balance[ids[0]].mean(axis=0)
        assert np.allclose(gaps.sum(axis=0),old_gap,atol=1e-12,rtol=0)
        for d,domain in enumerate(DOMAINS):
            orient='Q5 minus Q1' if d==0 else 'Q1 minus Q5'
            for k,z in enumerate(ids):
                for s,endpoint in enumerate(SCENARIOS[:2]):
                    low,high=interval(boot_means[:,k,d,s])
                    if panel=='A':prevalence.append(dict(system=system,domain=domain,quintile=k+1,
                        endpoint=endpoint,entities=len(z),prevalence=means[k,d,s],ci_low=low,ci_high=high))
            if panel=='A':
                for f,flow in enumerate(('adoption','abandonment','net')):
                    value=parts[d,f] if f<2 else changes[d,1]
                    distribution=boot_parts[:,d,f] if f<2 else boot_changes[:,d,1]
                    low,high=interval(distribution)
                    contributions.append(dict(system=system,domain=domain,orientation=orient,flow=flow,
                        contribution=value,ci_low=low,ci_high=high))
            for s,scenario in enumerate(SCENARIOS):
                low,high=interval(boot_changes[:,d,s]);glo,ghi=interval(boot_gaps[:,d,s])
                metrics.append(dict(system=system,panel=panel,domain=domain,orientation=orient,
                    scenario=scenario,entities=len(entities),initial_gap=gaps[d,0],final_gap=gaps[d,s],
                    change=changes[d,s],ci_low=low,ci_high=high,gap_ci_low=glo,gap_ci_high=ghi,draws=draws))
                for draw in range(draws):bootstrap.append(dict(system=system,panel=panel,domain=domain,
                    scenario=scenario,draw=draw+1,gap=boot_gaps[draw,d,s],change=boot_changes[draw,d,s]))
            for label,a,b in [('full_minus_symmetric',2,3),('full_minus_distance',2,4),('full_minus_observed',2,1)]:
                low,high=interval(boot_changes[:,d,a]-boot_changes[:,d,b])
                contrasts.append(dict(system=system,panel=panel,domain=domain,contrast=label,
                    difference=changes[d,a]-changes[d,b],ci_low=low,ci_high=high,draws=draws))
        coverage+=cells
        for s,scenario in enumerate(SCENARIOS):identities.append(dict(system=system,panel=panel,scenario=scenario,
            cognitive_gap=gaps[0,s],physical_gap=gaps[1,s],domain_gap_sum=gaps[:,s].sum(),
            former_balance_gap=old_gap[s],absolute_error=abs(gaps[:,s].sum()-old_gap[s])))
        print(f'{system} panel {panel}: {len(entities)} entities, {draws} paired draws; identities passed',flush=True)
    # Check the new observed accounting against the already audited old results.
    old=read(ROOT/'output/si/tables/05_balance_flow_contributions.csv')
    lookup={(r['system'],r['flow']):float(r['q5_minus_q1_contribution']) for r in old}
    for row in contributions:
        if row['flow']!='net':assert abs(row['contribution']-lookup[row['system'],row['domain'].lower()+'_'+row['flow']])<1e-10
    old_metrics=read(ROOT/'output/si/final/tables/05b_counterfactual_metrics.csv')
    for row in old_metrics:
        if row['modeled_only']!='FALSE':continue
        scenario=row['scenario'].removeprefix('state_')
        selected=[m for m in metrics if (m['system'],m['panel'],m['scenario'])==(row['system'],row['panel'],scenario)]
        assert len(selected)==2 and abs(sum(m['change'] for m in selected)-float(row['q5_change']))<1e-10
    return dict(prevalence=prevalence,observed_contributions=contributions,fitted_metrics=metrics,
        paired_contrasts=contrasts,bootstrap_draws=bootstrap,cell_coverage=coverage,identity_audit=identities)

def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--draws',type=int,default=1000);parser.add_argument('--seed',type=int,default=20260924)
    parser.add_argument('--output',type=Path,default=ROOT/'output/domain_decomposition')
    args=parser.parse_args()
    if args.draws<1000:parser.error('Use at least 1000 draws for publication intervals')
    source=ROOT/'output/si/final/tables/05b_counterfactual_cells.csv'
    if not source.is_file():raise SystemExit(f'Missing saved final endpoint cells: {source}')
    out=args.output.resolve()
    # Guard against using a manuscript or original-analysis directory as output.
    for protected in (ROOT/'output/si',):
        if out==protected or protected in out.parents:raise SystemExit('Use a directory outside the upstream SI outputs')
    out.mkdir(parents=True,exist_ok=True)
    results=analyze(load_cells(source),args.draws,args.seed)
    tables=out/'tables';tables.mkdir(exist_ok=True)
    for name,rows in results.items():write(tables/(name+'.csv'),rows)
    (out/'run_audit.json').write_text(json.dumps(dict(input=str(source.relative_to(ROOT)),
        input_sha256=hashlib.sha256(source.read_bytes()).hexdigest(),draws=args.draws,seed=args.seed,
        orientation={'Cognitive':'Q5 minus Q1','Physical':'Q1 minus Q5'},
        bootstrap='paired entity resampling within fixed initial-status quintiles; same draws across domains and scenarios',
        original_results_reproduced=True,models_refitted=False,probabilities_recalibrated=False,
        uncertainty='conditional on saved coefficients, classification and calibrated allocations'),indent=2)+'\n')
    print(f'Finished. Tables: {tables}')

if __name__=='__main__':main()
