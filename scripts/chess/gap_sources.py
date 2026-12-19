from historical_evidence import BASE,AJ,key,raw_games,scanner,flags
import csv,hashlib
out=BASE/'reports/gap_preview'
ledger=BASE/'rebuilds/full_two_pass_schedules_a4060ee1b1d0/identity_cleanup.csv'
def rows(path):
    with path.open(encoding='utf-8-sig',newline='') as f:
        yield from csv.DictReader(f)
def held():
    return [r for r in rows(ledger) if r['CleanupReason'].startswith('Career gap') and r['Category']=='Classical' and r['Date'][:4]<'2000']
if __name__=='__main__':
    out.mkdir(exist_ok=True)
    wanted={r['IdentityOriginalGameKey'] for r in held()}
    with (out/'sources.csv').open('w',newline='',encoding='utf8') as f:
        w=csv.writer(f)
        w.writerow(['key','date','round','hash','plies','flags'])
        def add(k,h,d,p):
            w.writerow([k,h['Date'],h.get('Round',''),d,p,flags(h['Event'],h.get('TimeControl',''),h.get('FEN',''),h.get('Variant',''))])
        for h,m,pos in raw_games():
            k=key(h,AJ)
            if k in wanted:
                t=scanner.mainline(m.decode('utf8','replace'))
                add(k,h,hashlib.sha256(' '.join(t).encode()).hexdigest() if t else '',len(t))
        for h in rows(BASE/'imports/pgnmentor/compiled_with_players/accepted_games.csv'):
            s='pgnmentor__'+h['source_file']
            k=key(h,s)
            if k not in wanted:k=key(dict(h,White=h['canonical_white'],Black=h['canonical_black']),s)
            if k in wanted:add(k,h,h['move_hash'],h['plies'])
