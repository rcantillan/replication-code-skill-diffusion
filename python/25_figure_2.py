#!/usr/bin/env python3
"""Render the eight refitted regressions; never estimates a model."""
from pathlib import Path
import csv
import math
from collections import defaultdict
from lib.plot_theme import plt, COLORS, STYLES, legend_handles

ROOT=Path(__file__).resolve().parents[1]
BASE=ROOT/'output/status_0_100'


def read(path):
    with path.open() as f:return list(csv.DictReader(f))


def main():
    coefficients=read(BASE/'tables/coefficients.csv')
    equivalent=read(BASE/'tables/refit_equivalence.csv')
    if len(equivalent)!=8 or any(r['converged'].upper()!='TRUE' for r in equivalent):
        raise ValueError('Eight converged refits are required')
    lookup={(r['system'],r['flow'],r['panel'],r['term']):r for r in coefficients}
    curves=defaultdict(list);export=[]
    for system in ['ONET','OOH']:
        factor=float(read(BASE/f'tables/{system.lower()}_scale.csv')[0]['multiplier'])
        # Reuse only the original model-support grid, mapped to the new units.
        # The plotted values come from the refitted coefficients, not old fits.
        original=read(ROOT/f'analysis/{system.lower()}/output/tables/baseline_status/regression_curves.csv')
        for r in original:
            flow,panel,domain,branch=r['event'],r['panel'],r['domain'],r['branch']
            gap=float(r['gap'])*factor
            beta={t:float(lookup[system,flow,panel,f'pc1_{t}:domain{domain}']['estimate'])
                  for t in ['dummy','up','down']}
            # Positive branch's zero endpoint denotes the 0+ limit.
            eta=beta['down']*min(gap,0)+beta['up']*max(gap,0)+beta['dummy']*(branch=='gap > 0')
            if abs(eta-float(r['log_hazard']))>1e-5:
                raise ValueError('New-unit curve differs from the affine-equivalent original')
            curves[system,flow,panel,domain,branch].append((gap,eta))
            export.append(dict(system=system,flow=flow,panel=panel,domain=domain,
                               branch=branch,gap=gap,log_hazard=eta))
    fig,axes=plt.subplots(2,4,figsize=(11.2,7.6),sharex=True,sharey=True)
    # Use the author-requested fixed display range in every panel.
    # Values outside this range remain in the exported data and are clipped visually.
    y_bound=2
    for row,flow in enumerate(['adoption','abandonment']):
        for col,(panel,system) in enumerate([('A','ONET'),('A','OOH'),('B','ONET'),('B','OOH')]):
            ax=axes[row,col];ax.set_box_aspect(1)
            ax.set_axisbelow(True)
            ax.yaxis.grid(True,color='#E9EEF2',linewidth=.42)
            ax.axvline(0,color='#AAB1B5',linewidth=.8)
            ax.axhline(0,color='#687984',linewidth=.7,linestyle=(0,(4,3)))
            ax.spines[['top','right']].set_visible(False)
            for s in ['left','bottom']:
                ax.spines[s].set_color('#39434A');ax.spines[s].set_linewidth(.6)
            ax.set_xlim(-100,100);ax.set_xticks([-100,-50,0,50,100])
            ax.set_ylim(-y_bound,y_bound)
            ax.set_yticks([-y_bound,-y_bound/2,0,y_bound/2,y_bound])
            ax.tick_params(length=2.8,width=.6,colors='#26343D',
                           labelleft=col==0,labelbottom=row==1,bottom=row==1)
            for line,domain in enumerate(['Cognitive','Physical']):
                for branch in ['gap <= 0','gap > 0']:
                    points=sorted(curves[system,flow,panel,domain,branch])
                    ax.plot([p[0] for p in points],[p[1] for p in points],
                        color=COLORS[domain],linestyle=STYLES[domain],linewidth=2)
                for side,component in enumerate(['down','up']):
                    r=lookup[system,flow,panel,f'pc1_{component}:domain{domain}']
                    label=f"β = {float(r['estimate']):.4f} ({float(r['se']):.4f})"
                    ax.text(.01+.52*side,1.16-.075*line,label,transform=ax.transAxes,
                        color=COLORS[domain],fontsize=5.8,fontweight='bold',
                        ha='left',va='center',clip_on=False)
            ax.plot(0,0,marker='o',markersize=2.4,color='#39434A',zorder=6)
            letter=chr(ord('A')+row*4+col)
            title=f"{letter}   {flow.title()} · {'source' if panel=='A' else 'target'} FE"
            ax.text(0,1.30,title,transform=ax.transAxes,fontweight='bold',
                    fontsize=9.2,color='#172B39',ha='left',va='center',clip_on=False)
    fig.subplots_adjust(left=.065,right=.985,top=.835,bottom=.16,wspace=.22,hspace=.52)
    for ax,name in zip(axes[0],['O*NET','OOH','O*NET','OOH']):
        box=ax.get_position()
        fig.text((box.x0+box.x1)/2,.975,name,ha='center',va='center',
                 fontsize=11,fontweight='bold',color='#172B39')
    fig.text(.525,.077,'Status gap (target − source; PC1 on 0–100 scale)',
             ha='center',fontsize=9.2,color='#26343D')
    fig.text(.017,.51,'Log-hazard difference (zero gap = 0)',rotation=90,
             va='center',fontsize=9.2,color='#26343D')
    fig.legend(handles=legend_handles(markers=False),loc='lower center',
               bbox_to_anchor=(.525,.015),ncol=2,frameon=False,fontsize=9)
    dest=ROOT/'output/figures';dest.mkdir(parents=True,exist_ok=True)
    stem='figure_2'
    for ext in ['pdf','png']:fig.savefig(dest/f'{stem}.{ext}',dpi=400,facecolor='white')
    plt.close(fig)
    with (BASE/'tables/regression_curves.csv').open('w') as f:
        writer=csv.DictWriter(f,fieldnames=list(export[0]));writer.writeheader();writer.writerows(export)
    print(f'Saved {dest/stem}.pdf and .png; all eight refits verified.')


if __name__=='__main__':main()
