"""Recover rounds and dates for unique rated/source key matches, without moving games."""
import csv
from historical_evidence import BASE, raw_games, key, AJ
from historical_duplicates import read

def main():
    lookup = {}
    for r in read(BASE/'Elo/game_history_classical.csv'):
        if r['Date'][:4]>='2000': continue
        k = r['GameKey'].split('|identity:')[0]
        lookup[k] = None if k in lookup else r['Seq']
    found = {}
    def add(k,h,ref):
        seq = lookup.get(k)
        if seq:
            found[seq] = None if seq in found else (h['Date'],h.get('Round',''),ref)
    for h,_,offset in raw_games():
        add(key(h,AJ),h,offset)
    for h in read(BASE/'imports/pgnmentor/compiled_with_players/accepted_games.csv'):
        source='pgnmentor__'+h['source_file']
        k=key(h,source)
        if k not in lookup:
            k=key(dict(h,White=h['canonical_white'],Black=h['canonical_black']),source)
        add(k,h,h['source_game'])
    out=BASE/'reports/tournament_sources.csv'
    with out.with_suffix('.tmp').open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.writer(f)
        w.writerow(['Seq','GameKey','Event','White','Black','OriginalDate','Round','OffsetOrGame'])
        for r in read(BASE/'Elo/game_history_classical.csv'):
            v=found.get(r['Seq'])
            if v and r['Date'][:4]<'2000':
                w.writerow([r[c] for c in ('Seq','GameKey','Event','White','Black')]+list(v))
    out.with_suffix('.tmp').replace(out)
    print(sum(bool(v) for v in found.values()))

if __name__=='__main__':
    main()
