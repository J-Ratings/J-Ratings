"""Compare the immediately preceding staged ratings with the recovery preview."""
import csv
import champions_compare as cc
from gap_sources import out,rows
from short_compare import base,load
before=list(rows(cc.folder/'ratings.csv'))
games=list(load(out/'latest.csv'))+[r for r in load('before.csv') if r[0]>='2000']
after=cc.capture(games)
with (out/'ratings.csv').open('w',encoding='utf-8-sig',newline='') as f:
    w=csv.writer(f)
    w.writerow(['Player','Version','Game','Date','Rating'])
    for name,title in cc.names.items():
        old=[r for r in before if r['Version']=='After' and r['Player']==title]
        for r in old:w.writerow([title,'Before',r['Game'],r['Date'],r['Rating']])
        a=after[name]
        for i,(d,x) in enumerate(a,1):w.writerow([title,'After',i,d,x])
        print(title,len(a)-len(old),a[0][0],a[-1][0],round(max(x for d,x in a)-max(float(r['Rating']) for r in old),1))
cc.folder=out
import champions_plot
