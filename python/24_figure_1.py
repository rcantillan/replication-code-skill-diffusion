#!/usr/bin/env python3
"""Compact descriptive figure with frequency-weighted horizontal quantile rugs."""
import os
os.environ.setdefault('MPLCONFIGDIR','/tmp/horizontal-focus-blocks-mpl')
from pathlib import Path
ROOT = Path(__file__).resolve().parents[1]
import numpy as np,pandas as pd,matplotlib.pyplot as plt,json
from matplotlib.patches import ConnectionPatch,Polygon,FancyBboxPatch,FancyArrowPatch
from matplotlib.lines import Line2D
from matplotlib.collections import LineCollection
from matplotlib.font_manager import FontProperties
from matplotlib.textpath import TextToPath
from matplotlib.backends.backend_pdf import PdfPages
from matplotlib.ticker import PercentFormatter
O=ROOT/'output/pdf/figure1_status_gap_rug';O.mkdir(parents=True,exist_ok=True)
cur=pd.read_csv(ROOT/'output/loess_check/curves_same_bins.csv');cur=cur[(cur.kind=='gap')&(cur.span==.75)]
bins=pd.read_csv(ROOT/'output/status_0_100/tables/descriptive_bins.csv');bins=bins[bins.displayed.astype(str).str.lower().isin(['true','1'])]
selected = pd.read_csv(ROOT / 'data/reference/figure1_examples.csv', dtype={'source': str, 'target': str})
for system, id_column in (('ONET', 'soc_code'), ('OOH', 'profile_id')):
    status = pd.read_csv(ROOT / f'output/status_0_100/tables/{system.lower()}_status.csv',
                         dtype={id_column: str}).set_index(id_column)['status_pc1']
    mask = selected['system'] == system
    selected.loc[mask, 'gap'] = selected.loc[mask, 'target'].map(status) - selected.loc[mask, 'source'].map(status)
if selected['gap'].isna().any():
    raise ValueError('Missing fitted status for a Figure 1 example')
examples = {key: rows for key, rows in selected.groupby(['system', 'flow', 'domain'])}
C={'Cognitive':'#277DAA','Physical':'#D96A28'};SIZE=5.0
plt.rcParams.update({'font.family':'DejaVu Sans','font.size':6,'text.color':'#202020','axes.labelcolor':'#202020','xtick.color':'#202020','ytick.color':'#202020','pdf.fonttype':42,'svg.fonttype':'none'})
# No occupation is shortened to make it fit; arrows and all exact names remain.
# At the requested horizontal block width, long triples wrap naturally.
checks=[]
def triad(fig,x,y,width,r,color):
 renderer=fig.canvas.get_renderer();left=x*fig.bbox.width;limit=width*fig.bbox.width-2
 metrics=TextToPath()
 def advance(text,prop):return metrics.get_text_width_height_descent(text,prop,False)[0]*fig.dpi/72
 step=SIZE*1.16/(fig.get_figheight()*72)
 target=r.target_label.split()
 tokens=[(t,True) for t in r.requirement.split()]+[('=',True)]+[(t,False) for t in r.source_label.split()]+[('→ '+target[0],False)]+[(t,False) for t in target[1:]]
 props={b:FontProperties(family='DejaVu Sans',size=SIZE,weight='bold' if b else 'normal') for b in [True,False]}
 gap=SIZE*.42*fig.dpi/72
 def runs(words):
  out=[]
  for word,style in words:
   if out and out[-1][1]==style:out[-1]=(out[-1][0]+' '+word,style)
   else:out.append((word,style))
  return out
 def measure(words):
  rr=runs(words)
  return sum(advance(text,props[bold]) for text,bold in rr)+max(0,len(rr)-1)*gap
 lines=[];current=[]
 for t in tokens:
  if current and measure(current+[t])>limit:lines.append(current);current=[]
  current.append(t)
 if current:lines.append(current)
 for k,words in enumerate(lines):
  xx=left
  for text,bold in runs(words):
   fig.text(xx/fig.bbox.width,y-k*step,text,fontsize=SIZE,weight='bold' if bold else 'normal',color=color if bold else '#252525',va='top',zorder=8)
   xx+=advance(text,props[bold])+gap
 return y-len(lines)*step-3.2/(fig.get_figheight()*72)

def vignette(fig,a,b,left,right,y):
 # Narrow at the actual gap interval; broad endpoint is exactly the list rim.
 c=np.array([left,y]);d=np.array([right,y])
 for i in range(35):
  t=i/35;u=(i+1)/35
  fig.add_artist(Polygon([(1-t)*a+t*c,(1-t)*b+t*d,(1-u)*b+u*d,(1-u)*a+u*c],transform=fig.transFigure,facecolor='#A5ADB3',edgecolor='none',alpha=.15*(1-t)+.025,zorder=.1))


# The compressed dyad tables preserve the complete risk-set frequency n.
# Equal-mass quantiles avoid saturating the rug with millions of marks.
RUG_MARKS=400
rug_audit=[]
rug_quantiles=[]
def add_rug(fig, ax, sys, flow, bounds):
 x,y,w,h=bounds
 raw=pd.read_csv(ROOT/f'output/loess_check/{sys.lower()}_{flow}_dyads.csv')
 strip=fig.add_axes([x,y,w,h],facecolor='white',zorder=2)
 strip.set(xlim=(-100,100),ylim=(0,1),xticks=[-100,-50,0,50,100],yticks=[])
 strip.spines[['top','left','right']].set_visible(False)
 strip.spines['bottom'].set_color('#555');strip.spines['bottom'].set_linewidth(.5)
 strip.tick_params(axis='x',labelsize=5.6,length=2,width=.5,pad=2)
 strip.axvline(0,c='#A5AAAD',lw=.5,zorder=0)
 for dom,lo,hi in [('Pooled',.12,.90)]:
  z=raw.groupby('x',as_index=False)['n'].sum().sort_values('x')
  assert np.isfinite(z.x).all() and (z.n>0).all()
  total=int(z.n.sum())
  expected=pd.read_csv(ROOT/'output/status_0_100/tables/descriptive_bins.csv')
  expected=expected[(expected.system==sys)&(expected.flow==flow)]
  assert total==int(expected.opportunities.sum())
  positions=(np.arange(RUG_MARKS)+.5)/RUG_MARKS
  # Generalized inverse empirical CDF; actual gap positions, no jitter.
  values=z.x.to_numpy()[np.searchsorted(np.cumsum(z.n.to_numpy()),positions*total,side='left')]
  segments=np.stack([np.column_stack([values,np.full(RUG_MARKS,lo)]),np.column_stack([values,np.full(RUG_MARKS,hi)])],axis=1)
  strip.add_collection(LineCollection(segments,colors='#555D63',linewidths=.22,alpha=.55))
  rug_audit.append(dict(system=sys,flow=flow,domain=dom,opportunities=total,marks=RUG_MARKS,percent_per_mark=100/RUG_MARKS,min_gap=float(z.x.min()),max_gap=float(z.x.max()),observations_outside_axis=int(z.loc[~z.x.between(-100,100),'n'].sum())))
  rug_quantiles.extend(dict(system=sys,flow=flow,domain=dom,quantile=float(q),gap=float(v)) for q,v in zip(positions,values))
 # Main rate plot ends at zero; rugs have their own vertical coordinates.
 ax.tick_params(axis='x',bottom=False,labelbottom=False)
 ax.spines['bottom'].set_visible(False)
 return strip

def panel(fig,bounds,sys,flow,mode,tag):
 x,y,w,h=bounds
 rug_h=2.0/(fig.get_figheight()*25.4)
 ax=fig.add_axes([x+w*.02,y+h*.49+rug_h,w*.90,h*.45-rug_h],facecolor='none',zorder=1)
 for dom in ['Cognitive','Physical']:
  q=cur[(cur.system==sys)&(cur.flow==flow)&(cur.domain==dom)].sort_values('x');b=bins[(bins.system==sys)&(bins.flow==flow)&(bins.domain==dom)]
  ax.plot(q.x,q.y,c=C[dom],lw=1,ls='-' if dom=='Cognitive' else (0,(3.5,2)),zorder=3)
  ax.scatter(b.gap,b.rate,s=7,marker='o' if dom=='Cognitive' else 'D',facecolor='white',edgecolor=C[dom],lw=.5,zorder=4)
 ymax=max(cur[(cur.system==sys)&(cur.flow==flow)].y.max(),bins[(bins.system==sys)&(bins.flow==flow)].rate.max());upper=np.ceil(ymax*1.08/.05)*.05
 ax.set(xlim=(-100,100),ylim=(0,upper),xticks=[-100,-50,0,50,100]);ax.set_yticks(np.arange(0,upper+.001,.1 if upper>=.3 else .05));ax.yaxis.set_major_formatter(PercentFormatter(1,decimals=0))
 ax.spines[['top','right']].set_visible(False)
 for side in ['left','bottom']:ax.spines[side].set_color('#555');ax.spines[side].set_linewidth(.5)
 ax.axvline(0,c='#A5AAAD',lw=.5,zorder=0);ax.yaxis.grid(True,color='#E9ECEE',lw=.35);ax.set_axisbelow(True);ax.tick_params(labelsize=5.6,length=2,width=.5,pad=2)
 add_rug(fig,ax,sys,flow,(x+w*.02,y+h*.49,w*.90,rug_h))
 if sys=='ONET':ax.set_ylabel('Event rate',fontsize=6,labelpad=4)
 ax.xaxis.label.set_bbox({'facecolor':'white','edgecolor':'none','pad':.6})
 for tick in ax.get_xticklabels():tick.set_bbox({'facecolor':'white','edgecolor':'none','pad':.25})
 ax.set_title(f'{tag}   {"O*NET" if sys=="ONET" else sys} · {flow.title()}',fontsize=7.5,weight='bold',loc='left',pad=7)
 top=y+.365*h
 # Same left-to-right sign arrangement in every panel.
 for j,(dom,title) in enumerate([('Physical','Sensory-physical'),('Cognitive','Socio-cognitive')]):
  bx=x+w*(.02+.50*j);bw=w*.46;rim=top+.010*h
  z=examples[(sys,flow,dom)]
  fig.add_artist(Line2D([bx,bx+bw],[rim,rim],transform=fig.transFigure,color='#CCD2D6',lw=.5,zorder=7))
  fig.text(bx,top-.012*h,title,fontsize=5.6,weight='bold',color=C[dom],va='top',zorder=8)
  cursor=top-.055*h
  for r in z.itertuples():cursor=triad(fig,bx,cursor,bw,r,C[dom])
  assert cursor>=y-.005,(sys,flow,dom,cursor,y)
  lo=float(z.gap.min());hi=float(z.gap.max());mid=(lo+hi)/2
  q=cur[(cur.system==sys)&(cur.flow==flow)&(cur.domain==dom)].sort_values('x');xx=np.linspace(lo,hi,40);yy=np.interp(xx,q.x,q.y)
  ax.plot(xx,yy,c=C[dom],lw=1.8,solid_capstyle='round',zorder=5)
  fig.canvas.draw()
  a,b=fig.transFigure.inverted().transform(ax.transData.transform([(lo,float(np.interp(lo,q.x,q.y))),(hi,float(np.interp(hi,q.x,q.y)))]))
  if mode=='arrow':
   fig.add_artist(ConnectionPatch(xyA=(mid,float(np.interp(mid,q.x,q.y))),coordsA=ax.transData,xyB=(bx+bw/2,rim+.0015),coordsB=fig.transFigure,arrowstyle='-|>',mutation_scale=7,lw=.7,color=C[dom],alpha=.75,shrinkA=2,shrinkB=0,zorder=.5))
  else:vignette(fig,a,b,bx,bx+bw,rim)
  checks.append(dict(system=sys,flow=flow,domain=dom,mode=mode,examples=len(z),font=SIZE,block_left=bx,block_right=bx+bw,connector_end_y=rim,content_bottom=cursor))
 return ax


schema_texts=[];schema_nodes=[]
def clean_schema(ax):
 ax.set(xlim=(0,1),ylim=(0,1));ax.axis('off')
 ax.text(-.026,.94,'A',fontsize=8.1,weight='bold',va='top',clip_on=False)
 for left,title,initial,final in [(0,'Adoption',False,True),(.53,'Abandonment',True,False)]:
  # An open, compact table replaces the large rounded cards.
  ax.plot([left+.014,left+.456],[.60,.60],color='#CBD3D8',lw=.55)
  for x,y,text,opts in [
   (left+.026,.88,title,dict(fontsize=7.1,weight='bold',ha='left',va='top',color='#222222')),
   (left+.285,.88,'Initial\nmeasurement',dict(fontsize=5.4,ha='center',va='top',color='#697780',linespacing=1.05)),
   (left+.415,.88,'Final\nmeasurement',dict(fontsize=5.4,ha='center',va='top',color='#697780',linespacing=1.05)),
   (left+.026,.40,'Initial holder',dict(fontsize=6.0,ha='left',va='center',color='#303A42')),
   (left+.026,.16,'Target',dict(fontsize=6.0,ha='left',va='center',color='#303A42'))]:
   t=ax.text(x,y,text,**opts);schema_texts.append(t)
  for x,y,present in [(left+.285,.40,True),(left+.285,.16,initial),(left+.415,.16,final)]:
   ax.scatter(x,y,s=19,facecolor='#283B47' if present else 'white',edgecolor='#283B47',lw=.8,zorder=5)
   schema_nodes.append((ax,x,y,19))
  ax.add_patch(FancyArrowPatch((left+.307,.16),(left+.393,.16),arrowstyle='-|>',mutation_scale=6.5,lw=.75,color='#7B8993'))
 for x,label,present in [(.385,'Present',True),(.535,'Absent',False)]:
  ax.scatter(x,-.16,s=10,facecolor='#283B47' if present else 'white',edgecolor='#283B47',lw=.7,clip_on=False)
  t=ax.text(x+.013,-.16,label,fontsize=5.3,color='#697780',va='center',ha='left',clip_on=False);schema_texts.append(t)

def check_schema(fig):
 fig.canvas.draw();renderer=fig.canvas.get_renderer()
 boxes=[t.get_window_extent(renderer) for t in schema_texts if t.figure is fig]
 errors=[]
 for i,a in enumerate(boxes):
  for b in boxes[i+1:]:
   if a.overlaps(b):errors.append('text-text')
 for ax,x,y,size in schema_nodes:
  if ax.figure is not fig:continue
  px,py=ax.transData.transform((x,y));rad=(np.sqrt(size)/2+.5)*fig.dpi/72
  for b in boxes:
   if b.x0<px+rad and b.x1>px-rad and b.y0<py+rad and b.y1>py-rad:errors.append('text-node')
 assert not errors,errors
 return {'text_boxes_checked':len(boxes),'overlaps':len(errors)}

# Positions are specified in physical millimetres, keeping readable type while
# removing the unused vertical space rather than shrinking the entire artwork.
H=215
fig=plt.figure(figsize=(180/25.4,H/25.4));clean_schema(fig.add_axes([.075,195/H,.885,17/H]))
for row,fl in enumerate(['adoption','abandonment']):
 for col,sys in enumerate(['ONET','OOH']):panel(fig,(.065+col*.48,(100-88*row)/H,.425,88/H),sys,fl,'vignette','BCDE'[row*2+col])
fig.text(.53,.036,'Status gap (target − initial holder)',ha='center',fontsize=6)
fig.legend(handles=[Line2D([0],[0],color=C['Cognitive'],lw=1,marker='o',ms=2.5,mfc='white',mew=.5,label='Socio-cognitive'),Line2D([0],[0],color=C['Physical'],lw=1,ls='--',marker='D',ms=2.3,mfc='white',mew=.5,label='Sensory-physical')],loc='lower center',bbox_to_anchor=(.53,.011),frameon=False,ncol=2,fontsize=6.2)
audit=check_schema(fig)
figures = ROOT / 'output/figures'
figures.mkdir(parents=True, exist_ok=True)
for ext in ('pdf', 'png'):
 fig.savefig(figures / f'figure_1.{ext}', dpi=350, facecolor='white')
plt.close(fig)
fig=plt.figure(figsize=(180/25.4,28/25.4));clean_schema(fig.add_axes([.075,6/28,.885,17/28]));audit_detail=check_schema(fig)
for ext in ['pdf','png']:fig.savefig(O/f'panel_A_compact_detail.{ext}',dpi=350,facecolor='white')
plt.close(fig)
selected.to_csv(O/'unchanged_32_triads.csv',index=False)
(O/'verification.json').write_text(json.dumps({'dimensions_mm':[180,H],'previous_dimensions_mm':[180,240],'panel_A_height_mm':17,'previous_panel_A_height_mm':24,'panel_A_height_reduction_percent':100*(1-17/24),'descriptive_row_origin_distance_mm':88,'previous_descriptive_row_origin_distance_mm':97.2,'row_distance_reduction_mm':9.2,'all_32_examples_unchanged':True,'triad_font_points':SIZE,'schema_text_node_overlap_check':audit,'schema_detail_overlap_check':audit_detail,'all_block_checks':checks,'original_curves_bins_four_panels_retained':True,'models_refitted':False,'loess_refitted':False,'top_panel_style':'open two-column measurement tables, no large cards','selected_zoom':'vignette','overall_title':False,'footnotes_inside':False},indent=2))
pd.DataFrame(rug_quantiles).to_csv(O/'rug_quantiles.csv',index=False)
(O/'rug_verification.json').write_text(json.dumps({'method':'400 midpoint quantiles of full empirical dyadic opportunity distribution, weighted by compressed frequency n; actual x positions, no jitter','domains':'pooled with original dyadic frequency weights; one neutral grey row per panel','percent_of_panel_opportunities_per_mark':100/RUG_MARKS,'all_denominators_match_original_bins':True,'panels':rug_audit},indent=2))
print(json.dumps(rug_audit,indent=2));print(O)
