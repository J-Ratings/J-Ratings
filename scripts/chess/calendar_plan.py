"""Offline calendar overlay for the frozen post-New-York integrity trial."""
from collections import Counter, defaultdict
from datetime import date
from functools import lru_cache
from pathlib import Path
import csv, re, unicodedata
from calendar_sources import C, P, OLD, read
from integrity_july import olympiad

@lru_cache(None)
def norm(s):
    return re.sub('[^a-z0-9]','',unicodedata.normalize('NFKD',s.lower()).replace('ø','o'))
@lru_cache(None)
def name(s):
    n=norm(re.sub(r' [A-Z]{3}$','',s.split(',')[0]))
    return {'janowski':'janowsky','kortschnoj':'korchnoi','kortchnoi':'korchnoi','kortschnoi':'korchnoi',
            'nimzovich':'nimzowitsch','nimzovitch':'nimzowitsch','tschigorin':'chigorin',
            'tchigorin':'chigorin','jussupow':'yusupov','smyslow':'smyslov','botwinnik':'botvinnik',
            'aljechin':'alekhine','bogoljubov':'bogoljubow','bogolyubov':'bogoljubow'}.get(n,n)
def valid(s):
    try:return date.fromisoformat(s.replace('.','-'))
    except ValueError:return None
def save(file,header,rows):
    with (C/file).open('w',newline='',encoding='utf-8-sig') as f:
        w=csv.writer(f);w.writerow(header.split());w.writerows(rows)
def events():
    bounds={r['Event']:r for r in read(C/'bounds.csv') if r['Start']}
    byhash=defaultdict(list)
    pair=defaultdict(list)
    count=Counter()
    scheduled_names={}
    for q in sorted((C/'public').glob('*.csv')):
        event=q.stem
        games=list(read(q))
        if not games:continue
        dates=defaultdict(set)
        for r in games:
            if valid(r['Date']):dates[r['Event'],r['Round']].add(valid(r['Date']))
        window={}
        if event in bounds and all(x['Round'].isdigit() for x in games):
            a,b=[valid(bounds[event][k]) for k in ('Start','End')]
            n=max(int(x['Round']) for x in games)
            if 2<=n<=36 and n-1<=(b-a).days<=3*n and min(int(x['Round']) for x in games)==1:
                anchors={1:a,n:b}
                for (_,rd),ds in dates.items():
                    if len(ds)==1:anchors[int(rd)]=next(iter(ds))
                keys=sorted(anchors)
                if all(a<=anchors[i]<anchors[j]<=b and (anchors[j]-anchors[i]).days>=j-i for i,j in zip(keys,keys[1:])):
                    for i,j in zip(keys,keys[1:]):
                        for k in range(i,j+1):
                            window[k]=date.fromordinal(anchors[i].toordinal()+round((k-i)*(anchors[j]-anchors[i]).days/(j-i)))
        for j,r in enumerate(games):
            result={'1-0':'1','0-1':'0','1/2-1/2':'0.5'}.get(r['Result'])
            if result is None:continue
            d=valid(r['Date']); method='published'
            rd=r['Round']
            if not d and len(dates[r['Event'],rd])==1 and rd not in ('','?','0'):
                d=next(iter(dates[r['Event'],rd]));method='same round'
            if not d and rd.isdigit() and int(rd) in window:
                d=window[int(rd)];method='estimated round'
            if not d and re.fullmatch(r'reggio-19(7[28]|8[689]|9[0-4])',event) and rd.isdigit() and 1<=int(rd)<=14:
                # Published December/January span, ordering estimate centred on New Year.
                end=max(int(t['Round']) for t in games if t['Round'].isdigit())
                d=date.fromordinal(date(int(event[-4:])+1,1,1).toordinal()+int(rd)-(end+1)//2)
                method='estimated New Year'
            if not d:continue
            if not 1800<=d.year<2020:continue
            a,b=name(r['White']),name(r['Black'])
            entry=(event,j,d.isoformat(),rd,method,r['Path'],norm(r['Site'].split(' ')[0]),a,b,result)
            scheduled_names[event+'#'+str(j+1)]=(r['White'],r['Black'])
            count[event]+=1
            if int(r['Plies'])>=16:byhash[r['Hash'],result].append(entry)
            pair[str(d.year),a,b,result].append(entry)
    print('Scheduled',sum(count.values()),'games in',len(count),'files',flush=True)
    return byhash,pair,scheduled_names

def local():
    for r in read(C/'local.csv'):
        if r['Date'].startswith('1992') and {r['White'],r['Black']}=={'Fischer, Robert J','Spassky, Boris V'}:continue
        if not (r['Date'].endswith('-07-01') or r['Date'].endswith('-15')):continue
        if valid(r['Raw']):continue
        if r['Raw'] and r['Raw'][:4]!=r['Date'][:4]:continue
        yield r
def group(r):
    return r['Date'][:4],r['Event'],r['Site']
def find(r,byhash):
    if not r['Digest']:return
    y=int(r['Date'][:4])
    exact=[x for x in byhash.get((r['Digest'],r['Score']),()) if abs(int(x[2][:4])-y)<=1 and
           (x[2][:4]==str(y) or re.search('hastings|reggio',x[0])) and
           name(r['White'])==x[7] and name(r['Black'])==x[8]]
    if len(exact)==1:return exact[0]
def supports(r,x):
    event=x[0];label=norm(r['Event'])
    if re.fullmatch(r'\d\dol[mw]',event):
        return ('olymp' in label or re.search(r'\bol(?:m|w|ympiad)?\b',r['Event'],re.I)) and not re.search('junior|student|blind|youth',label)
    if event.startswith('chigorin-'):return 'sochi' in label or 'chigorinmem' in label
    if event.startswith('asztalos-'):return 'asztalos' in label or 'gyula' in label
    if event.startswith('urs-'):
        return re.search(r'(ursch|churs|sovietch|ussrch|chussr)',label) and not re.search('team|jun|sem|qual|women|under|blitz',label)
    if event.startswith('wc'):
        return re.search('interzon|candidat',label) and ('iz' in event)==bool('interzon' in label)
    if event.startswith('irussia-'):return 'rusch' in label or 'kiev' in label
    if event.startswith('ger-'):return 'dsb' in label
    key=event.split('-')[0]
    if key=='it':
        prefix=re.sub(r'[0-9].*','',event[3:])
        return len(prefix)>3 and prefix in label
    return any(a in label for a in {'tata':['wijk','hoogoven','beverwijk','corus'],'tilburg':['tilburg','interpolis']}.get(key,[key]))
def main():
    byhash,pair,scheduled_names=events()
    fixed={r['Seq'] for r in read(P/'dates.csv') if r['Evidence']=='published'}
    orig={r['ArchiveSeq']:r['SourceDate'] for r in read(OLD/'july_conflicts.csv')}
    support=defaultdict(Counter)
    pins={}
    for r in local():
        x=find(r,byhash)
        if x:
            pins[r['Seq']]=x
            support[group(r)][x[0]]+=1
    print('Matched fingerprints',len(pins),flush=True)
    changes=[]; seen=defaultdict(list); conflicts=[]; resolved=Counter()
    for r in local():
        i=r['Seq'];y=r['Date'][:4];raw=r['Raw']; e=r['Event']
        if i in fixed:continue
        x=pins.get(i)
        link='moves'
        if x is None:
            counts=support.get(group(r),{})
            candidates=[t for t in pair.get((y,name(r['White']),name(r['Black']),r['Score']),())
                        if (counts.get(t[0],0)>=3 and len(counts)==1) or supports(r,t)]
            if len(candidates)>1 and r['Round'].isdigit() and int(r['Round'])>1:
                # Distinguish rematches only where labels and an independent source round agree.
                candidates=[t for t in candidates if t[3].split('.')[0]==r['Round'] and counts.get(t[0],0)>=3]
            if len(candidates)==1:
                x=candidates[0];link='pairing'
        new=rd=kind=event=url=slot=''
        if x:
            event,j,new,rd,kind,path=x[:6]
            slot=event+'#'+str(j+1)
            url='https://www.olimpbase.org/'+path
            # A different precise month may reflect a month-of-start convention.
            # Only an exact move match can override it.
            if raw[5:7].isdigit() and raw[5:7]!='00' and new[:7]!=raw[:7].replace('.','-') and link=='pairing':
                x=None
            if x:seen[slot].append((i,link,r['Digest'],r['Plies'],r['White'],r['Black'],r['Date'],new))
        if x is None:
            new=rd=kind=event=url=slot=''
            link=''
            if r['Date'].endswith('-07-01'):
                ol=olympiad(y,e)
                if ol and not raw[5:7].isdigit():
                    a,b,url=ol
                    new=date.fromordinal((valid(a).toordinal()+valid(b).toordinal())//2).isoformat()
                    kind='estimated window';event='Olympiad '+y;link='event'
                elif y=='1903' and e=='Vienna Gambit' and not raw[5:7].isdigit():
                    new='1903-05-14';kind='estimated window';event=e;link='event'
                    url='https://classicchess.com/events/vienna-kings-gambit-accepted-1903/about/'
                elif y=='1939' and e in ('Leningrad/Moscow','Leningrad/Moskva') and r['Round'].isdigit() and 1<=int(r['Round'])<=17:
                    anchors={1:3,6:10,8:12,12:19,16:27,17:32}
                    rd=r['Round'];a=max(k for k in anchors if k<=int(rd));b=min(k for k in anchors if k>=int(rd))
                    day=anchors[a] if a==b else anchors[a]+round((int(rd)-a)*(anchors[b]-anchors[a])/(b-a))
                    new=date.fromordinal(date(1939,1,1).toordinal()+day-1).isoformat()
                    kind='estimated round';event=e;link='event'
                    url='https://en.wikipedia.org/wiki/1939_in_chess'
                elif y=='1939' and e=='Buenos Aires Circulo' and not raw[5:7].isdigit():
                    new='1939-10-10';kind='estimated window';event=e;link='event'
                    url='https://en.wikipedia.org/wiki/Buenos_Aires_1939_chess_tournament'
                elif re.fullmatch(r'\d{4}\.(?:0[1-9]|1[0-2])\.(?:\?\?|00)',raw):
                    new=raw[:7].replace('.','-')+'-15';kind='source month';link='source'
        if not new:continue
        if i in orig:
            assert raw==orig[i]
            resolved[kind]+=1
        if new==r['Date'] and not rd:continue
        changes.append((i,r['Date'],new,rd,kind,link,event,slot,url,raw,r['Origin'],e))
    print('Prior month discrepancies',len(orig),resolved,flush=True)
    # Require the same scheduled game, players, colours, result and full move sequence.
    # A repeated pairing or short draw alone never removes a row.
    dropped={};ambiguous=set()
    sizes={r['Player']:int(r['CandidateGames']) for r in read(OLD/'peak_changes.csv')}
    def identity_quality(row):
        first=lambda n:norm(n.partition(',')[2]).rstrip()
        matches=sum(len(first(n))>1 and (first(ref).startswith(first(n)) or first(n).startswith(first(ref))) and len(first(ref))>1
                    for n,ref in zip(row[4:6],scheduled_names[k]))
        return (matches,sum(len(n.split(', ')[-1])>1 for n in row[4:6]),
                sum(sizes.get(n,0) for n in row[4:6]),-int(row[0]))
    for k,v in seen.items():
        if len(v)>1:
            strong=[r for r in v if r[1]=='moves' and int(r[3])>=36]
            if len(strong)>1 and len({r[2] for r in strong})==1:
                winner=max(strong,key=identity_quality)
                for r in strong:
                    if r!=winner:dropped[r[0]]=(r[0],winner[0],k,r[2],r[3],r[4],r[5],winner[4],winner[5])
            ambiguous.update(r[0] for r in v if r[1]!='moves')
        if len(v)>1:
            for row in v:conflicts.append((k,*row))
    filtered=[]
    for row in changes:
        i,old,new,rd,kind,link,event,slot,url,raw,ref,e=row
        if i in dropped:continue
        if i in ambiguous:
            if old.endswith('07-01') and re.fullmatch(r'\d{4}\.(?:0[1-9]|1[0-2])\.(?:\?\?|00)',raw):
                filtered.append((i,old,raw[:7].replace('.','-')+'-15','','source month','source','','','',raw,ref,e))
            continue
        filtered.append(row)
    changes=filtered
    save('duplicates.csv','Seq KeepSeq Slot Hash Plies White Black KeepWhite KeepBlack',dropped.values())
    print('Quarantined',len(dropped),'ambiguous',len(ambiguous))
    changes.sort(key=lambda z:int(z[0]))
    assert len({x[0] for x in changes})==len(changes)
    save('overlay.csv','Seq OldDate Date Round Evidence Link Tournament Slot URL RawDate SourceID OriginalEvent',changes)
    save('collisions.csv','Slot Seq Link Hash Plies White Black Before After',conflicts)
    print('Rows',len(changes),Counter(r[4] for r in changes),Counter(r[5] for r in changes),'collisions',len(conflicts))
if __name__=='__main__':main()
