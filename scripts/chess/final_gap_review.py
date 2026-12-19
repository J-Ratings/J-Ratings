"""Reviewed decisions for the 105 distinct records in the 12 exact-name gaps."""
from gap_sources import *
from collections import Counter,defaultdict
import datetime as dt
p=out.parent/'final_gap'
a=[r for r in rows(p/'evidence.csv') if r['Target']=='1']
assert len(a)==105
names=defaultdict(list)
for g in rows(out.parent/'elite_review/archive_candidates.csv'):
    if g['Type']=='exact':names[g['Offset']].append(g['Player'])
seen=set()
def dated(start,offset):
    return str(dt.date.fromisoformat(start)+dt.timedelta(days=offset))
def rule(r):
    w,b=r['White'],r['Black']
    e=r['Event']
    y=r['Date'][:4]
    rd=r['Round']
    def keep(reason,day=None,precision='year',round_no=''):
        if r['Digest'] in seen:return 'duplicate move score'
        assert int(r['Plies'])>=12 and w!=b
        seen.add(r['Digest'])
        r.update(Played=day or y+'-07-01',Precision=precision,RoundUsed=round_no,Reason=reason)
        return 'restore'
    if 'Fischer, Robert J' in (w,b):
        return 'same moves as 1961 match' if y=='1981' else 'Fischer identity unsupported'
    if e=='Chislehurst':return keep('Owen-Zukertort match; four distinct scores')
    if e=='Paris' and y=='1933':
        if 'Zuckerman, Bernard' in (w,b):return 'opponent born in 1943'
        return keep('Paris 1933 round',dated('1933-10-19',int(rd)-1),'round',rd)
    if e=='Paris' and y=='1939':return keep('Rossolimo and Chaude de Silans draw')
    if e=='Berlin':return 'Rellstab initial and date uncertain'
    if e=='Siberia':return 'Euwe opponent and format uncertain'
    if e.startswith('Oslo'):return keep('Oslo paired archive copies')
    if e=='Bad Orb Open':return 'Szabo namesake risk; no GM identifier'
    if e=='URS Army Ch':return 'Onischuk identity unconfirmed'
    if e.startswith('Wch U20'):
        return keep('Teesside junior championship',dated('1973-07-16' if 'prel' in e else '1973-07-25',int(rd)-1),'round',rd)
    if e=='FRG Ch U18 int 3rd' or e=='Lone Pine Open':
        return keep('Dated game',r['Date'].replace('.','-'),'source',rd)
    if e in ('Wch U18','Shiene'):
        if e=='Shiene' and r['Digest'] not in seen:return 'unverified alternative label'
        return keep('Skien junior championship','1979-08-03','event')
    if e in ('Groningen','Groningen ch-EU junior','EU Ch junior','EU Ch jr Groningen NED','EU Ch U20'):
        if rd=='?':
            assert r['Digest'] in seen
            return 'duplicate move score'
        n=2 if b=='Rivas Pastor, Manuel' else int(rd)
        return keep('Groningen 1979-80 junior championship',dated('1979-12-20',round((n-1)*15/12)),'round',str(n))
    if e=='EU Ch U20 7879':
        r['White']=w.rstrip('.')
        return keep('Groningen 1978-79 junior championship',dated('1978-12-21',round((int(rd)-1)*15/12)),'round',rd)
    if e in ('Balkaniad U18 10th','Balkaniad U20 11th'):return keep('Boys Balkaniad',y+'-10-15','month')
    if e in ('YUG-34ch','JUG-34ch'):return keep('Bjelovar 1979',round_no=rd)
    if e=='JUG-URS':return keep('Yugoslavia v USSR 1979')
    if e=='Balkaniad tt' and y=='1977':
        r['White']=w.rstrip('.')
        return keep('Albena boys Balkaniad')
    return 'event or player still uncertain'
for r in sorted(a,key=lambda r:r['Event']=='Shiene'):
    r['Player']=' / '.join(names[r['Offset']])
    r['Decision']=rule(r)
added=[r for r in a if r['Decision']=='restore']
gr=[r for r in added if r['Reason'].startswith('Groningen 1979')]
assert sorted(int(r['RoundUsed']) for r in gr)==list(range(1,14))
def score(r):
    s={'1-0':1,'0-1':0,'1/2-1/2':.5}[r['Result']]
    return s if r['White']=='Chernin, Alexander' else 1-s
assert sum(map(score,gr))==10.5
print(Counter(r['Decision'] for r in a),Counter(r['Player'] for r in added))
with (p/'decisions.csv').open('w',encoding='utf-8-sig',newline='') as f:
    w=csv.DictWriter(f,sorted(set().union(*(r.keys() for r in a))))
    w.writeheader()
    w.writerows(a)
