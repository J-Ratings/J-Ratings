"""Offline chronology proposals. Preserve source keys and distinguish inferred days."""
from classical_review_sources import OUT, rows, source
import csv, json, re, unicodedata
from collections import defaultdict,Counter
from datetime import date
windows={
 'urs-1951':('1951-11-11','1951-12-14'),
 'wcupgma-1989a':('1989-03-20','1989-04-20'),
 'wcupgma-1989c':('1989-08-12','1989-09-03'),
 'wcupgma-1991a':('1991-09-22','1991-10-13'),
 'linares-1989':('1989-02-18','1989-03-05'),
 'tilburg-1991':('1991-10-17','1991-11-04'),
 'reggio-1989':('1989-12-28','1990-01-09')}
labels={'urs-1940':'urs|soviet','urs-1951':'urs|soviet','wc1951-wch':'wch|world|fide|moscow',
 'tilburg-1991':'tilburg|interpolis','reggio-1989':'reggio|89/90','reggio-1990':'reggio|90/91','reggio-1991':'reggio|91/92'}
def read(p):
    with p.open(encoding='utf-8-sig') as f:yield from csv.DictReader(f)
def surname(n):
    return re.sub('[^a-z]','',unicodedata.normalize('NFKD',n.split(',')[0].lower()).replace('ø','o'))
def pairing(r):
    return surname(r['White']),surname(r['Black']),r['Result']
def interpolate(a,b,i,n):
    return date.fromordinal(a.toordinal()+round((b-a).days*i/n)).isoformat()
def main():
    dropped={x['GameKey'] for x in read(OUT/'proposals.csv')}
    lookup=defaultdict(list)
    for f in OUT.glob('*.json'):
        url,games=json.loads(f.read_text())
        name=f.stem
        n=max(int(x['Round']) for x in games)
        for x in games:
            rd=int(x['Round'])
            if '?' not in x['Date']:
                day=x['Date'].replace('.','-')
                kind='published'
            elif name in windows:
                a,b=map(date.fromisoformat,windows[name])
                day=interpolate(a,b,rd-1,n-1)
                kind='estimated window'
            else:continue
            lookup[pairing(x)].append((name,day,rd,kind,url,x['Hash'],x['Plies'],x['Site'].split()[0]))
    hashes=defaultdict(set)
    for s in read(OUT/'sources.csv'):hashes[s['key']].add(s['hash'])
    meta={}
    for f in (OUT.parent/'tournament_sources.csv',OUT/'later_rounds.csv'):
        for x in read(f):
            k=x['GameKey'].split('|identity:')[0]
            v=(x['OriginalDate'],x['Round'],x.get('Site',''))
            meta[k]=v if meta.get(k,v)==v else None
    groups=defaultdict(list)
    plan={}
    counts=Counter()
    def record(r,day,rd,kind,event,ref):
        if day!=r['Date']:
            plan[r['GameKey']]=[r['GameKey'],r['Date'],day,rd,kind,event,ref]
    for r in rows():
        if r['GameKey'] in dropped:continue
        counts['games']+=1
        k=source(r)
        raw,rd,site=meta.get(k) or ('','','')
        partial='?' in raw or '00' in raw[5:].split('.')
        if partial:counts['partial']+=1
        if raw and rd.isdigit() and 1<=int(rd)<=30 and (site or len(r['Event'])>=7):
            groups[r['Date'][:4],r['Event'],site].append((int(rd),r,raw))
        if raw and not partial:continue
        if not raw and not r['Date'].endswith('-07-01'):continue
        if not partial and not k.startswith(r['Date']+'|'):continue
        y=r['Date'][:4]
        candidates=[]
        if y in ('1940','1951','1989','1990','1991','1992'):
            for name,day,num,kind,url,h,plies,city in lookup.get(pairing(r),[]):
                if y not in (day[:4],name.split('-')[-1][:4]):continue
                matched=hashes.get(k)=={h} and plies>=16
                label=labels.get(name,city+'|world cup|gma' if name.startswith('wcup') else city)
                if matched or (name!='wc1951-wch' and re.search(label,r['Event'],re.I)):
                    candidates.append((matched,name,day,num,kind,url))
        if any(c[0] for c in candidates):candidates=[c for c in candidates if c[0]]
        if len(candidates)>1 and rd.isdigit():candidates=[c for c in candidates if c[3]==int(rd)]
        if len(candidates)==1:
            matched,name,day,num,kind,url=candidates[0]
            if matched or (raw and partial and (raw[5:7] in ('??','00',day[5:7]) or name.startswith('reggio'))):
                record(r,day,num,kind,name,url)
                continue
    for (year,event,site),games in groups.items():
        if len(games)<8 or any(r['GameKey'] in plan for _,r,_ in games):continue
        anchors=defaultdict(list)
        occupancy=Counter()
        for num,r,raw in games:
            for side in ('White','Black'):occupancy[num,r[side]]+=1
            if '?' not in raw and '00' not in raw[5:].split('.') and raw.replace('.','-')==r['Date']:
                anchors[num].append(date.fromisoformat(r['Date']))
        if len(anchors)<3 or max(occupancy.values())>1:continue
        if any(len(set(v))!=1 for v in anchors.values()):continue
        keys=sorted(anchors)
        if any(not 0<(anchors[j][0]-anchors[i][0]).days<=3*(j-i) for i,j in zip(keys,keys[1:])):continue
        for num,r,raw in games:
            if '?' not in raw and '00' not in raw[5:].split('.'):continue
            if not keys[0]<=num<=keys[-1]:continue
            if num in anchors and len(anchors[num])>=2:
                day=anchors[num][0].isoformat()
                kind='same round'
            elif num not in anchors:
                i=max(k for k in keys if k<num)
                j=min(k for k in keys if k>num)
                if (anchors[j][0]-anchors[i][0]).days!=j-i:continue
                day=interpolate(anchors[i][0],anchors[j][0],num-i,j-i)
                kind='estimated consecutive'
            else:continue
            if raw[5:7] in ('??','00',day[5:7]):
                record(r,day,num,kind,event,site+' '+str([(k,str(anchors[k][0])) for k in keys]))
    slots=defaultdict(list)
    for change in plan.values():
        if change[4] in ('published','estimated window'):
            slot=(change[5],change[3],*(surname(x) for x in change[0].split('|')[3:5]))
            slots[slot].append(change)
    with (OUT/'round_collisions.csv').open('w',newline='',encoding='utf-8-sig') as f:
        w=csv.writer(f)
        w.writerow(['Tournament','Round','White','Black','GameKey'])
        for slot,dups in slots.items():
            if len(dups)>1:
                for row in dups:
                    w.writerow([*slot,row[0]])
                    del plan[row[0]]
    print(counts,Counter(x[4] for x in plan.values()))
    with (OUT/'chronology.csv').open('w',newline='',encoding='utf-8-sig') as f:
        w=csv.writer(f)
        w.writerow(['GameKey','OldDate','NewDate','Round','Evidence','Tournament','Reference'])
        w.writerows(plan.values())
if __name__=='__main__':main()


