"""Review only. Cross-check gap holds against event files without changing ratings."""
import csv
from collections import Counter,defaultdict
from pathlib import Path
from audit_pgnmentor_import import records,BASE

def read(path):
    with path.open(encoding='utf-8-sig',newline='') as f:
        yield from csv.DictReader(f)

def signature(r):
    return (r['Date'][:4],r['White'],r['Black'],r['Result'])

def main():
    out=BASE/'reports/champions'
    holds=[r for r in read(BASE/'rebuilds/full_two_pass_schedules_a4060ee1b1d0/identity_cleanup.csv')
           if r['CleanupReason'].startswith('Career gap') and r['Category']=='Classical' and r['Date'][:4]<'2000']
    counts=Counter()
    byname=defaultdict(list)
    for r in holds:
        for n in r['GapExcludedPlayers'].split('; '):
            byname[n].append(r)
            counts[n]+=1
    with (out/'gap_priority.csv').open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.writer(f)
        w.writerow(['FlaggedName','HeldRecords','FirstYear','LastYear','DistinctOpponents','OnlyFlaggedPlayer'])
        for n,count in counts.most_common():
            rows=byname[n]
            years=[r['Date'][:4] for r in rows]
            w.writerow([n,count,min(years),max(years),len({r['Black'] if r['White']==n else r['White'] for r in rows}),sum(r['GapExcludedPlayers']==n for r in rows)])
    tests={'Lasker, Emanuel':['Zurich1934','Moscow1935','Moscow1936','Nottingham1936'],
           'Steinitz, William':['London1862','London1866','Paris1867','Dundee1867','Baden1870','London1872','Vienna1873']}
    existing=Counter(signature(r) for r in read(BASE/'reports/historical_special/pool.csv') if r['Date'][:4]<'1937')
    bysig=defaultdict(list)
    for r in holds:bysig[signature(r)].append(r)
    evidence=[]
    for player,files in tests.items():
        for file in files:
            for r in records(BASE/'imports/pgnmentor'/(file+'.pgn')):
                if player not in (r['White'],r['Black']):continue
                evidence.append((player,file,r))
    hits=Counter(signature(r) for _,_,r in evidence)
    from historical_evidence import key
    source=defaultdict(list)
    for rec in read(BASE/'imports/pgnmentor/compiled_with_players/accepted_games.csv'):
        if rec['Date'][:4]>'1936':continue
        filename='pgnmentor__'+rec['source_file']
        for k in {key(rec,filename),key(dict(rec,White=rec['canonical_white'],Black=rec['canonical_black']),filename)}:
            source[k].append(rec['move_hash'])
    rows=[]
    for player,file,r in evidence:
        k=signature(r)
        matches=bysig[k]
        if not matches:status='unmatched'
        elif hits[k]!=1 or existing[k]:status='ambiguous or present'
        elif r['plies']<16 or r['FEN'] or r['Result']=='*':status='inspect score'
        elif not any(x['GapExcludedPlayers']==player for x in matches):status='other identity flagged'
        elif len(matches)>1:status='multiple held copies'
        else:status='single candidate'
        if status=='single candidate':
            held=matches[0]
            hashes=source[held['GameKey'].split('|identity:')[0]]
            if hashes==[r['move_hash']] and r['plies']>=40:
                status='matching full moves'
        rows.append([player,file,*k,r['Round'],r['source_game'],r['plies'],r['move_hash'],status,len(matches),existing[k],' / '.join(x['GameKey'] for x in matches)])
    with (out/'gap_event_check.csv').open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.writer(f)
        w.writerow('Champion File Year White Black Result Round SourceGame Plies MoveHash Status HeldMatches ExistingMatches HeldKeys'.split())
        w.writerows(rows)
    for n in tests:
        print(n,Counter(r[10] for r in rows if r[0]==n),Counter(r[1] for r in rows if r[0]==n))
    print(len(holds),len(byname))
if __name__=='__main__':main()

