#!/usr/bin/env python3
"""Render longitudinal SI data using the active manuscript figure theme."""
from __future__ import annotations
import csv
import os
from pathlib import Path
os.environ.setdefault('MPLCONFIGDIR', '/tmp/skill-diffusion-matplotlib')
from matplotlib.ticker import PercentFormatter
from lib.plot_theme import plt, COLORS, MARKERS, STYLES, legend_handles
from lib.si_display import LAST_DISPLAYED_STEP

ROOT = Path(__file__).resolve().parents[1]
TABLES = ROOT / 'output/si/tables'
DEST = ROOT / 'output/figures'
SYSTEMS = ('ONET', 'OOH')
NAMES = {'ONET': 'O*NET', 'OOH': 'OOH'}
INK = '#24343F'

def read(name, directory=TABLES):
    with (directory / name).open(newline='') as f:
        return list(csv.DictReader(f))

def axis(ax, letter, title):
    ax.set_axisbelow(True)
    ax.yaxis.grid(True, color='#E9EEF2', linewidth=.45)
    ax.spines[['top','right']].set_visible(False)
    for s in ('left','bottom'):
        ax.spines[s].set_color('#39434A'); ax.spines[s].set_linewidth(.6)
    ax.tick_params(length=2.8, width=.6, colors=INK)
    ax.set_title(title, loc='left', pad=12)
    ax.text(-.12, 1.07, letter, transform=ax.transAxes, fontweight='bold',
            fontsize=12, color=INK)

def save(fig, stem):
    DEST.mkdir(parents=True, exist_ok=True)
    for ext in ('pdf','png'):
        fig.savefig(DEST / f'{stem}.{ext}', dpi=300, facecolor='white')
    plt.close(fig)

def transitions():
    rows=[r for r in read('01b_consecutive_rates.csv')
          if int(r['measurement'])-1<=LAST_DISPLAYED_STEP[r['system']]]
    fig,axes=plt.subplots(2,2,figsize=(7.1,5.6))
    for i,flow in enumerate(('adoption','abandonment')):
        for j,sys in enumerate(SYSTEMS):
            ax=axes[i,j]; axis(ax,'ABCD'[i*2+j],f'{NAMES[sys]} | {flow.title()}')
            for domain in COLORS:
                r=sorted((r for r in rows if r['system']==sys and r['flow']==flow and r['domain']==domain),
                         key=lambda r:int(r['measurement']))
                x=[int(t['measurement'])-1 for t in r]
                ax.plot(x,[float(t['rate']) for t in r],color=COLORS[domain],marker=MARKERS[domain],
                        linestyle=STYLES[domain],markersize=4,linewidth=1.8,markerfacecolor='white')
            ticks=sorted({int(r['measurement'])-1 for r in rows if r['system']==sys})
            ax.set_xticks(ticks); ax.set_xticklabels([f'{k}→{k+1}' for k in ticks])
            ax.set_ylim(bottom=0); ax.yaxis.set_major_formatter(PercentFormatter(1))
            ax.set_xlabel('Consecutive empirical measurements'); ax.set_ylabel('Observed transition rate')
    fig.legend(handles=legend_handles(markers=True),loc='lower center',ncol=2,frameon=False,bbox_to_anchor=(.5,0))
    fig.subplots_adjust(left=.1,right=.97,bottom=.15,top=.93,hspace=.5,wspace=.35)
    save(fig,'figure_S2')

if __name__ == "__main__":
    transitions()
