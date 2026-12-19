"""Index the original PGN evidence by archive key, retaining ambiguous alternatives."""
from historical_evidence import BASE, raw_games, AJ, key, scanner
from integrity_scan import P,read
import csv,hashlib,shutil

C=P/'calendar'
OLD=C/'previous'
def main():
    OLD.mkdir(parents=True,exist_ok=True)
    for f in ['candidate.txt','candidate_daily.json','candidate_flags.csv','peak_changes.csv','podium_review.csv','two_pass_monthly.csv','july_events.csv','july_conflicts.csv','july_olympiads.csv','changes.csv','review.html','candidate_ratings.csv']:
        if not (OLD/f).exists(): shutil.copyfile(P/f,OLD/f)
    lookup={}
    for r in read(P/'history.csv'):
        if r['Date']>='2020':break
        k=r['GameKey'].split('|identity:')[0]
        if k.startswith(r['Date'][:4]+'-07-01|') or r['Date'].endswith('07-01'):
            lookup.setdefault(k,[]).append(r['Seq'])
    print('Source keys',len(lookup),flush=True)
    with (C/'source.csv').open('w',newline='',encoding='utf8') as f:
        w=csv.writer(f)
        w.writerow('Seq Date Round Site EventDate Plies Hash SourceID'.split())
        for h,m,pos in raw_games(2020):
            k=key(h,AJ)
            if k not in lookup:
                k=key(dict(h,White=h.get('White','').rstrip('.'),Black=h.get('Black','').rstrip('.')),AJ)
            if k not in lookup:continue
            t=scanner.mainline(m.decode('utf8','replace'))
            w.writerow([' '.join(lookup[k]),h['Date'],h.get('Round',''),h.get('Site',''),h.get('EventDate',''),len(t),hashlib.sha256(' '.join(t).encode()).hexdigest(),pos])
        for h in read(BASE/'imports/pgnmentor/compiled_with_players/accepted_games.csv'):
            s='pgnmentor__'+h['source_file']
            for k in {key(h,s),key(dict(h,White=h['canonical_white'],Black=h['canonical_black']),s)}:
                if k in lookup:w.writerow([' '.join(lookup[k]),h['Date'],h['Round'],'','',h['plies'],h['move_hash'],s+':'+h['source_game']])
if __name__=='__main__': main()
