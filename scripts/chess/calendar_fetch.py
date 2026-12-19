"""Cache only schedule evidence and fingerprints for the offline calendar trial."""
import csv,io,json,re,hashlib,time,sys,urllib.request,zipfile
from calendar_sources import C,scanner
from pathlib import Path
folder=C/'public'
folder.mkdir(exist_ok=True,parents=True)
def get(path):
    time.sleep(.45)
    req=urllib.request.Request('https://www.olimpbase.org/'+path,headers={'User-Agent':'J-Ratings historical schedule research/1.0'})
    with urllib.request.urlopen(req,timeout=18) as f:
        return f.read(32_000_000)
def fetch(path):
    name=path.split('/')[-1].split('.')[0]
    target=folder/(name+'.csv')
    if target.exists():return
    data=get(path)
    if data.startswith(b'PK'):
        z=zipfile.ZipFile(io.BytesIO(data))
        data=b'\n'.join(z.read(x) for x in z.namelist() if x.lower().endswith('.pgn'))
    rows=[]
    for g in data.replace(b'\r',b'').split(b'[Event "')[1:]:
        a,_,moves=g.partition(b'\n\n')
        h=dict(re.findall(r'^\[(\w+) "(.*)"\]$', '[Event "'+a.decode('latin1'),re.M))
        if not all(k in h for k in ['White','Black','Date','Round','Result']):continue
        t=scanner.mainline(moves.decode('latin1'))
        rows.append([h.get(k,'') for k in 'Date Round White Black Result Site Event EventDate'.split()]+[len(t),hashlib.sha256(' '.join(t).encode()).hexdigest(),path])
    if not rows:raise ValueError('no schedule')
    with target.open('x',encoding='utf8',newline='') as f:
        w=csv.writer(f);w.writerow('Date Round White Black Result Site Event EventDate Plies Hash Path'.split());w.writerows(rows)
    print(name,len(rows),flush=True)
def run(paths):
    for path in paths:
        try: fetch(path)
        except Exception as e:print('Skipped',path,str(e),flush=True)
if __name__=='__main__':
    run(sys.argv[1:])
