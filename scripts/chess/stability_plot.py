import csv
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from stability import out
fig,axes=plt.subplots(3,1,figsize=(12,5.1))
fig.subplots_adjust(left=.19,right=.97,top=.77,bottom=.2,hspace=.42)
fig.text(.035,.9,'How often would the animation change?',weight='bold',fontsize=19,color='#193047')
fig.text(.035,.83,'Monthly classical top 10, 1950?1999    /    Each narrow bar represents one month.',fontsize=11,color='#344d62')
colors=['#e6edf3','#8ebbd0','#147773','#c24b26']
for ax,key,desc in zip(axes,['original_vs_latest','reviewed_vs_latest','latest_vs_sensitivity'],['All corrections','Latest duplicate pass','Restore 308 records']):
    rows=list(csv.DictReader((out/(key+'_1950.csv')).open(encoding='utf-8-sig')))
    status=[3 if r['LeaderChanged']=='True' else 2 if int(r['Entrants']) else 1 if int(r['PositionsChanged']) else 0 for r in rows]
    ax.imshow([status],aspect='auto',interpolation='nearest',extent=(1950,2000,0,1),cmap=matplotlib.colors.ListedColormap(colors),vmin=0,vmax=3)
    ax.text(-.015,.5,desc,ha='right',va='center',transform=ax.transAxes,fontsize=10,color='#193047')
    ax.set_yticks([])
    ax.set_xticks(list(range(1950,2000,10)))
    ax.tick_params(axis='x',labelbottom=ax==axes[-1],length=0,pad=6)
    for y in range(1960,2000,10):ax.axvline(y,color='white',lw=1)
    ax.spines[:].set_visible(False)
for x,c,s in zip([.035,.245,.47,.76],colors,['Same order','Order only','Top 10 membership','Different No. 1']):
    fig.text(x,.058,'   ',bbox={'facecolor':c,'edgecolor':'none','pad':1})
    fig.text(x+.025,.058,s,color='#193047',fontsize=10)
fig.savefig(out/'stability.png',dpi=200)
