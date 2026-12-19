import csv,datetime as dt
from pathlib import Path
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
import matplotlib.dates as md
out=Path(__file__).resolve().parents[2]/'Chess/pipeline_data/reports/short_comparison'
series={'Before':{},'After':{}}
import sys
player=sys.argv[1] if len(sys.argv)>1 else 'Nigel Short'
for r in csv.DictReader((out/(player.split()[-1].lower()+'.csv')).open()):
    series[r['series']][r['date'][:7]]=float(r['rating'])
def index(s):return int(s[:4])*12+int(s[5:])-1
months=[dt.date(i//12,i%12+1,1) for i in range(min(index(min(s)) for s in series.values()),max(index(max(s)) for s in series.values())+1)]
def values(s):
    v=float('nan')
    for d in months:
        v=s.get(d.isoformat()[:7],v)
        yield v
b,a=[list(values(s)) for s in series.values()]
diff=[y-x for x,y in zip(b,a)]
print(min(diff),max(diff),months[diff.index(min(diff))],months[diff.index(max(diff))],diff[months.index(dt.date(1999,12,1))])
navy='#152e46';blue='#4165ac';orange='#c4511a'
fig,(ax,sub)=plt.subplots(2,1,figsize=(13,7.6),sharex=True,gridspec_kw={'height_ratios':[2.2,1]})
fig.subplots_adjust(top=.79,left=.083,right=.965,bottom=.14,hspace=.32)
fig.text(.083,.92,player,size=26,weight='bold',color=navy)
fig.text(.083,.869,'Classical J-Rating   /   '+months[0].strftime('%B %Y')+' - '+months[-1].strftime('%B %Y'),size=14,color=navy)
for panel in (ax,sub):
    panel.spines[:].set_visible(False)
    panel.tick_params(length=0,pad=8,labelcolor=navy,labelsize=11)
    panel.grid(axis='y',color='#dfe6ed')
    panel.set_axisbelow(True)
    panel.axvspan(months[0],dt.date(2000,1,1),color='#f2f6fa',zorder=-1)
ax.plot(months,b,color=blue,lw=2.5,label='Before')
ax.plot(months,a,color=orange,lw=1.6,label='After cleanup - preview')
ax.legend(loc='lower right',ncol=2,frameon=False,fontsize=12,bbox_to_anchor=(1,1.02))
ax.set_title('Month-end rating',loc='left',weight='bold',color=navy,pad=12)
sub.set_title('Change in rating points  -  after minus before',loc='left',weight='bold',color=navy,pad=10)
sub.axhline(0,color=navy,lw=.9)
sub.fill_between(months,diff,0,color=orange,alpha=.26)
sub.plot(months,diff,color=orange,lw=1.2)
sub.xaxis.set_major_locator(md.YearLocator(5))
sub.xaxis.set_major_formatter(md.DateFormatter('%Y'))
sub.set_xlim(months[0],months[-1])
fig.text(.083,.042,'Shading marks the years reviewed. Both series carry the last rating forward in months without games.',color=navy,size=11)
fig.savefig(out/(player.replace(' ','_')+'.png'),dpi=140)


