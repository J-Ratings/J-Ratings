"""Local source index for elite history and ambiguous game identifiers."""
from classical_review_sources import OUT,AJ,raw_games,key,scanner,BASE
from classical_chronology import read
import csv,hashlib
P=OUT.parent/'integrity'
P.mkdir(exist_ok=True)
H=BASE/'Elo/game_history_classical.csv'
def build():
    elite=set()
    for r in read(H):
        for s in ('White','Black'):
            if float(r['R'+s[0].lower()+'_After'])>=2650:elite.add(r[s])
    wanted={r['GameKey'].split('|identity:')[0] for r in read(H) if r['White'] in elite or r['Black'] in elite}
    print(len(elite),len(wanted),flush=True)
    with (P/'elite_source.csv').open('w',newline='',encoding='utf8') as f:
        w=csv.writer(f)
        w.writerow(['key','date','round','site','plies','hash','offset','tc'])
        for h,m,pos in raw_games(2020):
            k=key(h,AJ)
            if k not in wanted:
                k=key(dict(h,White=h.get('White','').rstrip('.'),Black=h.get('Black','').rstrip('.')),AJ)
            if k not in wanted:continue
            t=scanner.mainline(m.decode('utf8','replace'))
            w.writerow([k,h['Date'],h.get('Round'),h.get('Site'),len(t),hashlib.sha256(' '.join(t).encode()).hexdigest(),pos,h.get('TimeControl')])
if __name__=='__main__':build()
