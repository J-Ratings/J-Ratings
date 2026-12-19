"""Cache published schedule metadata for a fixed historical review, no game scoresheets saved."""
from calendar_sources import scanner,P
import csv,urllib.request as u,re,time,hashlib
folder=P/'podium'/'schedules'
events="""vienna-1898 janowski-showalter-match-1898-99 schlechter-janowski-1902 vienna-kings-gambit-accepted-1903 bad-pistyan-1922 manhattan-1913 marshall-duras-match-1913""".split()
def fetch(e):
    f=folder/(e+'.csv')
    if f.exists():return
    url='https://classicchess.com/events/'+e+'/games/'
    time.sleep(10)
    raw=u.urlopen(u.Request(url+'pgn/',headers={'User-Agent':'J-Ratings historical date research/1.0'}), timeout=14).read(3000000).replace(b'\r',b'')
    rows=[]
    for part in raw.split(b'[Event "')[1:]:
        head,_,moves=part.partition(b'\n\n')
        h=dict(re.findall(r'^\[(\w+) "(.*)"\]$', '[Event "'+head.decode('utf8','replace'),re.M))
        t=scanner.mainline(moves.decode('utf8','replace'))
        rows.append([h[k] for k in 'Date Round White Black Result'.split()]+[len(t),hashlib.sha256(' '.join(t).encode()).hexdigest(),url])
    if not rows:return
    print(e,len(rows),sum('?' not in x[0] for x in rows),sum('?' not in x[1] for x in rows),flush=True)
    with f.open('x',encoding='utf8',newline='') as out:
        w=csv.writer(out);w.writerow('Date Round White Black Result Plies Hash URL'.split());w.writerows(rows)
if __name__=='__main__':
    folder.mkdir(exist_ok=True,parents=True)
    for e in events:
        try:fetch(e)
        except Exception as err:print(e,str(err))
