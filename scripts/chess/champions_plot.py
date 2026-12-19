from champions_compare import folder,names
from collections import defaultdict
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.backends.backend_pdf import PdfPages
from matplotlib.ticker import MaxNLocator
import csv,datetime as dt, math
series=defaultdict(list)
for r in csv.DictReader((folder/'ratings.csv').open(encoding='utf-8-sig')):
    d=dt.date.fromisoformat(r['Date'])
    series[r['Player'],r['Version']].append((d,float(r['Rating'])))
players=list(names.values())
ink='#142e43';grey='#526879';blue='#365db6';red='#cb4c1d'
def get(p):
    return series[p,'Before'],series[p,'After']
def year(d):
    return d.year+(d-dt.date(d.year,1,1)).days/(dt.date(d.year+1,1,1)-dt.date(d.year,1,1)).days
def header(fig,title,detail):
    fig.text(.056,.938,title,size=21,weight='bold',color=ink)
    fig.text(.056,.897,detail,color=grey,size=11)
    fig.text(.713,.94,'Before',color=blue,weight='bold',size=13)
    fig.text(.822,.94,'After cleanup',color=red,weight='bold',size=13)
def style(ax):
    ax.spines[:].set_visible(False)
    ax.set_axisbelow(True)
    ax.grid(axis='y',color='#dae3ec',lw=.8)
    ax.tick_params(length=0,pad=5,labelsize=9,color=grey,labelcolor=grey)
    ax.xaxis.set_major_locator(MaxNLocator(6,integer=True))
    ax.yaxis.set_major_locator(MaxNLocator(4))
    ax.ticklabel_format(axis='x',style='plain',useOffset=False)
def draw(ax,p,full=False):
    b,a=get(p)
    peak=lambda t:max(t,key=lambda v:v[1])
    left=min(year(t[0][0]) for t in (b,a))
    right=max(year(t[-1][0]) for t in (b,a))
    pad=(right-left)*.025
    ax.set_xlim(left-pad,right+pad)
    style(ax)
    for s,c,l in [(b,blue,1.7),(a,red,1.25)]:
        daily=dict(s)
        ax.step([year(d) for d in daily],daily.values(),where='post',lw=l,color=c,alpha=.94)
        ax.scatter([year(d) for d in daily],list(daily.values()),s=5 if len(daily)<100 else 1,color=c)
    if not full:
        ax.text(0,1.22,p,color=ink,fontsize=14,weight='bold',transform=ax.transAxes)
        ax.text(0,1.065,f'Peak  {peak(b)[1]:,.1f} → {peak(a)[1]:,.1f}      Games  {len(b):,} → {len(a):,}',color=grey,size=10,transform=ax.transAxes)
    else:
        ax.set_ylabel('Classical J-Rating',color=grey)
def group(groupnames,title,slug,pdf):
    rows=math.ceil(len(groupnames)/2)
    fig,axes=plt.subplots(rows,2,figsize=(13,3.45*rows+1.1))
    fig.subplots_adjust(left=.067,right=.968,top=.819 if rows==3 else .793,bottom=.10,hspace=.72,wspace=.19)
    header(fig,title,'Classical J-Ratings   /   Last rating on each recorded date   /   Peaks include every game')
    for ax,p in zip(axes.flat,groupnames):draw(ax,p)
    if len(groupnames)%2:
        ax=axes.flat[-1];ax.axis('off')
        ax.text(.04,.8,'Reading these charts',weight='bold',size=14,color=ink)
        ax.text(.04,.6,'Each panel uses its own scale. Flat stretches can reflect\\nmissing dates or gaps in the game record. The two lines\\noverlap where the ratings changed very little.'.replace('\\n','\n'),size=11,color=grey,va='top',linespacing=1.6)
    fig.text(.056,.025,'Staged preview  /  Historical dates include estimates. Coverage follows the named player records in J-Ratings.',size=10,color=grey)
    pdf.savefig(fig)
    fig.savefig(folder/(slug+'.png'),dpi=135)
    plt.close(fig)

with PdfPages(folder/'Champions.pdf') as pdf:
    for ix,(a,b,title) in enumerate([(0,6,'Morphy to Euwe'),(6,12,'Botvinnik to Fischer'),(12,17,'Karpov to Carlsen'),(17,21,'Additional FIDE champions')]):
        group(players[a:b],title,'group'+str(ix+1),pdf)
    for i,p in enumerate(players):
        b,a=get(p)
        fig,(ax,sub)=plt.subplots(2,1,figsize=(13,8),sharex=True,gridspec_kw={'height_ratios':[2.4,1]})
        fig.subplots_adjust(left=.085,right=.955,top=.735,bottom=.15,hspace=.32)
        header(fig,p,'Classical J-Ratings    /    Last rating on each recorded date    /    Game-by-game peak shown below')
        for j,(t,c,version) in enumerate(((b,blue,'Before'),(a,red,'After   '))):
            day,r=max(t,key=lambda z:z[1])
            fig.text(.085,.836-j*.045,f'{version}     {len(t):,} games     |     {t[0][0]} to {t[-1][0]}     |     Peak  {r:,.1f}  on  {day}',size=12,color=c)
        draw(ax,p,True)
        style(sub)
        bd,ad=dict(b),dict(a)
        dates=sorted(set(bd)|set(ad))
        vals=[];xx=[]
        for d in dates:
            if d in bd:before=bd[d]
            if d in ad:after=ad[d]
            if max(b[0][0],a[0][0])<=d<=min(b[-1][0],a[-1][0]):
                vals.append(after-before);xx.append(year(d))
        sub.axhline(0,lw=.9,color=grey)
        sub.fill_between(xx,vals,step='post',color=red,alpha=.16)
        sub.step(xx,vals,where='post',lw=1.2,color=red)
        sub.set_ylabel('After − before',color=grey)
        fig.text(.085,.055,'Staged preview. Dates can be estimates. Differences use the latest recorded rating within the shared date range.',size=10,color=grey)
        pdf.savefig(fig);plt.close(fig)
