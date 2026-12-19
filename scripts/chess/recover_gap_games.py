"""Recover named careers from the frozen gap ledger, keeping uncertain records in review."""
from gap_sources import BASE,rows,held,out,flags
from collections import defaultdict,Counter
import csv,re,datetime

games=held()
assert len(games)==29906
source=defaultdict(list)
for h in rows(out/'sources.csv'):
    source[h['key']].append(h)
def pair(r):
    return (r['Date'][:4],r['White'],r['Black'])
wanted=set(map(pair,games))
existing=set()
career=defaultdict(set)
opponents=defaultdict(set)
for r in rows(BASE/'Elo/game_history_classical.csv'):
    w,b=r['White'],r['Black']
    if pair(r) in wanted:existing.add(pair(r))
    for n,o in [(w,b),(b,w)]:
        career[n].add(int(r['Date'][:4]))
        opponents[n].add(o)
def names(r):
    return r['GapExcludedPlayers'].split('; ')
peers=defaultdict(set)
for r in games:
    for n in names(r):
        peers[n].add(r['Black'] if n==r['White'] else r['White'])
def eligible(n,y):
    if not career[n] or 'petros' in n.lower():return False
    if not re.search(r', [^\W\d_]{3}',n):return False
    if max(max(career[n]),y)-min(min(career[n]),y)>65:return False
    if min(abs(y-t) for t in career[n])>24:return False
    return len(peers[n]&opponents[n])>=2 or (len(peers[n])>=4 and len(peers[n]&opponents[n])>=1)
groups=defaultdict(list)
assigned={}
for r in games:groups[r['IdentityOriginalGameKey']].append(r)
for k,g in groups.items():
    a=source[k]
    # Only match whole sets with interchangeable metadata. No inferred round.
    if len(a)==len(g)>1 and len({(h['date'],h['flags']) for h in a})==1 and all(not r['Round'] for r in g):
        for r,h in zip(sorted(g,key=lambda x:int(x['CleanupInputRow'])),a):
            assigned[r['CleanupInputRow']]=h
def evidence(r):
    if r['CleanupInputRow'] in assigned:return assigned[r['CleanupInputRow']]
    a=source[r['IdentityOriginalGameKey']]
    if len(a)>1 and r['Round']:a=[h for h in a if h['round']==r['Round']]
    if len(a)==1:return a[0]
    return {}
def check(r,h):
    y=int(r['Date'][:4])
    if any('petrosian, tigran' in n.lower() and (n!='Petrosian, Tigran V' or not 1942<=y<=1983) for n in pair(r)[1:]):return 'namesake'
    if flags(r['Event']) or h.get('flags','') not in ('','PGN Classical') or re.search(r'\b(exh|simul\w*|odds|consult|corr|blind|computer|theme|thematic|casual|free games)\b',r['Event'],re.I):return 'special'
    if not all(n in pair(r)[1:] and eligible(n,y) for n in names(r)):return 'identity review'
    if not h or not h['hash'] or int(h['plies'])<8:return 'source review'
    if pair(r) in existing:return 'existing pairing'
    return ''
def rank(r):
    h=evidence(r)
    return (h.get('date','????').count('?'),r['Event'] in ('Tournament','It'),r['SourceFile']!='Ajedrez Data - OTB.pgn',int(r['CleanupInputRow']))
seen=defaultdict(list)
counts=Counter()
with (out/'decisions.csv').open('w',newline='',encoding='utf-8-sig') as f:
    wr=csv.DictWriter(f,list(games[0])+['Decision','OriginalDate','DayEstimatedFromMonth','MoveHash'])
    wr.writeheader()
    for r in sorted(games,key=rank):
        h=evidence(r)
        reason=check(r,h)
        group=seen[tuple(n.split(',')[0] for n in pair(r))]
        if not reason and group:
            if any(x['hash']==h['hash'] for x in group):reason='matching moves review'
            elif any((x['date']==h['date'] and '?' not in h['date']) or
                     ('?' in x['date']+h['date'] and
                      (x['key'].split('|')[-1]!=r['SourceFile'] or r['Event'] in ('Tournament','It')) and
                      x['key'].split('|')[-2]==r['Result'] and
                      {x['key'].split('|')[1],r['Event']}!={'Moscow','Nottingham'})
                     for x in group):reason='possible overlap'
        original=r['Date']
        if not reason:
            group.append(h)
            if len(groups[r['IdentityOriginalGameKey']])>1:
                r['GameKey']+='|recovered:'+r['CleanupInputRow']
            d=h['date']
            if re.fullmatch(r'\d{4}\.(0[1-9]|1[012])\.(\?\?|00)',d):r['Date']=d[:7].replace('.','-')+'-15'
        counts[reason or 'restore']+=1
        wr.writerow(dict(r,Decision=reason or 'restore',OriginalDate=original,DayEstimatedFromMonth=r['Date']!=original,MoveHash=h.get('hash','')))
print(counts)
