#!/usr/bin/env python3
"""Render the SII figure with the manuscript theme and package named replacements.

Writes the figure and its caption in a dedicated output directory.
"""
import argparse
import hashlib
import json
from pathlib import Path

import numpy as np
from matplotlib.lines import Line2D
from matplotlib.ticker import MaxNLocator, PercentFormatter

from lib.endpoint_data import read_csv
from lib.plot_theme import plt, COLORS, LABELS
from lib.plot_theme import style
from lib.sii_models import ROOT

GROUPS = [('ONET', 'Cognitive'), ('ONET', 'Physical'), ('OOH', 'Cognitive'), ('OOH', 'Physical')]
INK='#26343D'
GREY='#929EA6'
FITTED_PATH = ('common', 'relatedness', 'directional')
def continuous_trend(x,y,grid,fraction=.4):
    """Descriptive local linear smoother, tricube weights, no rank grouping."""
    result=[]
    neighbors=max(3,int(np.ceil(len(x)*fraction)))
    for center in grid:
        distance=np.abs(x-center)
        bandwidth=max(np.partition(distance,neighbors-1)[neighbors-1],1e-8)
        weight=np.maximum(0,1-(distance/bandwidth)**3)**3
        design=np.column_stack((np.ones(len(x)),x-center))
        fit=np.linalg.lstsq(design*np.sqrt(weight)[:,None],y*np.sqrt(weight),rcond=None)[0]
        result.append(fit[0])
    return np.asarray(result)


def select(rows,system,domain,**filters):
    matched=[r for r in rows if r['system']==system and r['domain']==domain and
             all(r.get(k)==v for k,v in filters.items())]
    if len(matched)!=1:
        raise ValueError(f'Expected one saved estimate: {system}/{domain}/{filters}')
    return matched[0]


def point(ax,x,row,color,marker='o',open_marker=False):
    value,lo,hi=[float(row[k]) for k in ('change_pp','ci_low_pp','ci_high_pp')]
    ax.vlines(x,lo,hi,color=color,lw=.7,zorder=2)
    ax.hlines([lo,hi],x-.04,x+.04,color=color,lw=.7)
    ax.plot(x,value,marker,color=color,ms=3.2,markerfacecolor='white' if open_marker else color,
            markeredgewidth=.8,zorder=3)
    return lo,hi


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--input',type=Path,default=ROOT/'output/sii_decomposition/pdf_protocol')
    parser.add_argument('--output', type=Path, default=ROOT/'output/figure3')
    parser.add_argument('--input-project', type=Path, help='Use this location for the turnover data')
    args=parser.parse_args();source=args.input.resolve()
    out=args.output.resolve()
    figures=ROOT/'output/figures';figures.mkdir(parents=True,exist_ok=True)
    protocol=json.loads((source/'protocol.json').read_text())
    project=args.input_project.resolve() if args.input_project else ROOT
    turnover_path=project/'output/profile_turnover_diagnostics/entity_metrics.csv'
    turnover=[r for r in read_csv(turnover_path) if r['variant']=='all_native' and r['domain']=='All']
    ranks={(r['system'],r['entity']):r for r in read_csv(source/'tables/entity_ranks.csv') if r['panel']=='A'}
    if {(r['system'],r['entity']) for r in turnover}!=set(ranks):
        raise ValueError('Turnover and SII populations differ')
    for r in turnover:
        ref=ranks[r['system'],r['entity']]
        if int(r['available_requirements'])!=int(float(ref['cognitive_denominator'])+float(ref['physical_denominator'])):
            raise ValueError('Turnover and SII inventories differ')
    metrics=read_csv(source/'tables/metrics.csv')
    fig=plt.figure(figsize=(7.1,8.7),facecolor='white')
    # A/B/C are three major sections. The allocation section uses four
    # small multiples compare the selected allocations under both specifications.
    fig.text(.105,.975,'A   Recorded skill turnover',fontsize=9.5,fontweight='bold',color=INK)
    ax=fig.add_axes([.105,.795,.87,.135]);style(ax)
    handles=[]
    for system,color,marker,ls,label in [('ONET',INK,'o','-','O*NET'),
                                       ('OOH','#8898A3','^','--','OOH')]:
        rows=[r for r in turnover if r['system']==system]
        x=np.array([float(ranks[system,r['entity']]['rank'])*100 for r in rows])
        y=np.array([float(r['jaccard_distance'])*100 for r in rows])
        ax.scatter(x,y,s=4,color=color,marker=marker,alpha=.16,edgecolors='none',rasterized=True)
        grid=np.linspace(x.min(),x.max(),100)
        ax.plot(grid,continuous_trend(x,y,grid),color=color,ls=ls,lw=1.3)
        changed=np.mean([float(r['gross_change'])>0 for r in rows])*100
        handles.append(Line2D([0],[0],color=color,ls=ls,marker=marker,ms=3,lw=1.2,
            label=f'{label} (n = {len(rows)}; {changed:.1f}% with change)'))
    ax.set_ylim(-2,102);ax.set_xlim(-1,101)
    ax.set_yticks([0,50,100]);ax.yaxis.set_major_formatter(PercentFormatter(100,decimals=0))
    ax.set_ylabel('Profile turnover',fontsize=8)
    ax.set_xticks([0,25,50,75,100],['0\nLowest','25','50','75','100\nHighest'])
    ax.set_xlabel('Initial-status rank (continuous percentile)',fontsize=8,labelpad=-1)
    fig.legend(handles=handles,loc='center',bbox_to_anchor=(.54,.949),ncol=2,
               frameon=False,fontsize=7,handlelength=2,columnspacing=1.4)
    fig.text(.105,.722,'B   Observed flow decomposition',fontsize=9.5,fontweight='bold',color=INK)
    ax=fig.add_axes([.105,.562,.87,.125]);style(ax)
    ax.axhline(0,color='#AAB1B5',lw=.6)
    tick_x=[];tick_labels=[]
    for i,(system,domain) in enumerate(GROUPS):
        for j,flow in enumerate(('adoption','abandonment','net')):
            row=select(metrics,system,domain,panel='A',flow=flow,scenario='observed')
            value,lo,hi=[float(row[k]) for k in ('change_pp','ci_low_pp','ci_high_pp')]
            x=4*i+j
            ax.bar(x,value,width=.65,color=GREY if flow=='net' else COLORS[domain],alpha=.88)
            ax.vlines(x,lo,hi,color=INK,lw=.7)
            ax.hlines([lo,hi],x-.07,x+.07,color=INK,lw=.7)
            tick_x.append(x);tick_labels.append(('Adopt.','Loss','Net')[j])
        label=f'{"O*NET" if system=="ONET" else "OOH"}\n{LABELS[domain]}'
        ax.text(4*i+1,-.30,label,transform=ax.get_xaxis_transform(),ha='center',va='top',
                fontsize=7,color=COLORS[domain],linespacing=1.3)
    ax.set_xlim(-.7,14.7);ax.set_ylim(-5.3,9.3);ax.set_yticks([-4,0,4,8])
    ax.set_xticks(tick_x,tick_labels,fontsize=6.5)
    ax.set_ylabel('Change in SII (pp)',fontsize=8)
    fig.text(.105,.465,'C   Observed and reference changes',fontsize=9.5,fontweight='bold',color=INK)
    legend=[Line2D([0],[0],color=INK,marker='o',ls='-',ms=3,lw=1,label='Spec. A: source + skill FE'),
            Line2D([0],[0],color=INK,marker='s',markerfacecolor='white',ls='--',ms=3,lw=1,label='Spec. B: target + skill FE'),
            Line2D([0],[0],color=GREY,marker='v',ls='None',ms=3,label='Common'),
            Line2D([0],[0],color=INK,marker='D',ls='None',ms=3,label='Observed')]
    fig.legend(handles=legend,loc='center',bbox_to_anchor=(.54,.434),ncol=2,frameon=False,
               fontsize=6.8,handlelength=2,columnspacing=1.2)
    stage_labels=['Common','Relatedness','Directional\nstatus','Observed']
    observed_position = len(FITTED_PATH)
    for i,(system,domain) in enumerate(GROUPS):
        col=i%2;row=i//2
        ax=fig.add_axes([.105+.47*col,.275-.205*row,.40,.105]);style(ax)
        ax.axhline(0,color='#AAB1B5',lw=.6)
        ax.set_title(f'{"O*NET" if system=="ONET" else "OOH"} · {LABELS[domain]}',
                     loc='left',fontsize=8,fontweight='bold',pad=4,color=COLORS[domain])
        bounds=[]
        for panel,marker,ls,shift in [('A','o','-',-.035),('B','s','--',.035)]:
            rows=[select(metrics,system,domain,panel=panel,flow='net',scenario=s)
                  for s in FITTED_PATH]
            values=[float(r['change_pp']) for r in rows]
            xx=np.arange(len(FITTED_PATH),dtype=float);xx[1:]+=shift
            ax.plot(xx,values,color=COLORS[domain],ls=ls,lw=1)
            for k in range(1,len(FITTED_PATH)):
                bounds.extend(point(ax,xx[k],rows[k],COLORS[domain],marker,panel=='B'))
        for scenario,x,color,marker in [('common',0,GREY,'v'),('observed',observed_position,INK,'D')]:
            r=select(metrics,system,domain,panel='A',flow='net',scenario=scenario)
            bounds.extend(point(ax,x,r,color,marker))
        low=min(min(bounds),0);high=max(max(bounds),0);span=max(high-low,.5)
        ax.set_ylim(low-.1*span,high+.15*span);ax.set_xlim(-.3,observed_position+.3)
        ax.yaxis.set_major_locator(MaxNLocator(nbins=3))
        ax.set_xticks(range(len(stage_labels)),stage_labels,fontsize=6.2,rotation=24,ha='right')
        ax.tick_params(axis='y',labelsize=7)
        ax.set_ylabel('Change in SII (pp)',fontsize=7)
    stem=figures/'figure_3'
    for ext in ('pdf','png'):fig.savefig(stem.with_suffix('.'+ext),dpi=400,facecolor='white')
    plt.close(fig)
    manifest=dict(input_protocol=str(source/'protocol.json'),
        theme_source='python/lib/plot_theme.py',
        font='Liberation Sans',domain_colors=COLORS,figure_size_inches=[7.1,8.7],
        panel_c_scenarios=[*FITTED_PATH, 'observed'],
        inputs={str(p):hashlib.sha256(p.read_bytes()).hexdigest() for p in
                (source/'tables/metrics.csv',source/'tables/entity_ranks.csv',turnover_path)})
    out.mkdir(parents=True,exist_ok=True)
    (out/'manifest.json').write_text(json.dumps(manifest,indent=2)+'\n')
    print(f"Figure: {stem.with_suffix('.pdf')}")


if __name__ == "__main__":
    main()
