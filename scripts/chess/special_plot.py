import csv,datetime as dt
from pathlib import Path
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
import matplotlib.dates as md
base=Path(__file__).resolve().parents[2]/'Chess/pipeline_data/reports'
fig,ax=plt.subplots(figsize=(11,5.2))
fig.subplots_adjust(left=.08,right=.96,top=.76,bottom=.19)
fig.text(.08,.9,'Garry Kasparov   /   Classical J-Rating',size=20,weight='bold',color='#182f47')
for folder,label,color in [('short_comparison','Previous preview','#bc5426'),('historical_special','After special-game exclusions','#006b72')]:
    pts={r['date']:float(r['rating']) for r in csv.DictReader((base/folder/'kasparov.csv').open()) if r['series']=='After' and '1992-10'<=r['date']<'1995'}
    print(folder,[(d,round(v,2)) for d,v in pts.items() if d in ('1993-02-15','1993-07-01','1994-07-01','1994-12-15')])
    times=[dt.date.fromisoformat(d) for d in pts]
    ax.step(times,list(pts.values()),where='post',lw=2.4,color=color,label=label)
    ax.scatter(times,list(pts.values()),s=20,color=color)
    v=pts['1993-07-01']
    ax.text(dt.date(1993,8,1),v+4,f'{v:,.1f}',weight='bold',color=color)
ax.set_ylim(2770,2885)
ax.xaxis.set_major_locator(md.MonthLocator(bymonth=[1,4,7,10]))
ax.xaxis.set_major_formatter(md.DateFormatter('%b %Y'))
ax.tick_params(length=0,pad=7,labelcolor='#182f47')
ax.grid(axis='y',alpha=.25)
ax.spines[:].set_visible(False)
ax.legend(loc='lower left',bbox_to_anchor=(0,1),ncol=2,frameon=False)
fig.text(.08,.04,'Each point shows the last rating on a recorded date. 1 July includes games whose exact dates are unknown.',color='#435569')
fig.savefig(base/'historical_special/Kasparov_1993.png',dpi=145)
