from classical_chronology import OUT, read
import datetime as dt
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
import matplotlib.dates as md
fig,axes=plt.subplots(2,2,figsize=(12,6.7))
for ax,(p,y) in zip(axes.flat,[('Botvinnik',1940),('Botvinnik',1951),('Karpov',1989),('Karpov',1991)]):
    for f,scenario,label,color in [('trial','Trial','Previous trial','#a75443'),('chronology_trial','Chronology','Revised dates','#007477')]:
        series=[(dt.date.fromisoformat(x['Date']),float(x['Rating']),int(x['Games'])) for x in read(OUT/(f+'.csv')) if x['Scenario']==scenario and x['Player'].startswith(p+',')]
        start=dt.date(y,1,1)
        end=dt.date(y+1,1,15)
        prev=[v for d,v,n in series if d<start][-1]
        pts=[(start,prev,0)]+[z for z in series if start<=z[0]<=end]
        pts.append((end,pts[-1][1],0))
        ax.step([z[0] for z in pts],[z[1] for z in pts],where='post',color=color,lw=1.8,label=label)
        print(p,y,scenario,'July 1 games, change',[(n,round(v-pts[i-1][1],1)) for i,(d,v,n) in enumerate(pts) if d==dt.date(y,7,1)],'worst step',round(min(z[1]-a[1] for a,z in zip(pts,pts[1:])),1))
    ax.set_title(f'{p}   /   {y}',loc='left',fontweight='bold')
    ax.xaxis.set_major_locator(md.MonthLocator(bymonth=[1,4,7,10]))
    ax.xaxis.set_major_formatter(md.DateFormatter('%b %Y'))
    ax.grid(alpha=.17)
    ax.spines[['top','right']].set_visible(False)
axes.flat[0].legend(frameon=False,fontsize=9)
fig.suptitle('Classical J-Ratings   |   Same games, revised chronology',fontsize=15)
fig.tight_layout()
fig.savefig(OUT/'chronology.png',dpi=150)
