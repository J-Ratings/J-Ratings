"""Extend source coverage to colour suffixes, flagged names and special sites."""
from integrity_index import P,read,raw_games,AJ,key,csv,hashlib,scanner
import re
def main():
    watched=set()
    for x in read(P/'history.csv'):
        if re.search(r'\((wh|bl)\)|Fischer, Bobby|Fischer, Robert$|Petrosian$|Short, Nigel ENG',x['White']+'|'+x['Black']+'|'+x['GameKey']) or x['White'] in ('Petrosian','Fischer, Robert') or x['Black'] in ('Petrosian','Fischer, Robert'):
            watched.add(x['GameKey'].split('|identity:')[0])
    special=re.compile(r'\b(rapid\w*|blitz\w*|blind\w*|simul\w*|armageddon|handicap|odds|bullet|correspondence|active chess|corr|amber|ordix)\b',re.I)
    with (P/'extra.csv').open('w',newline='',encoding='utf8') as f:
        w=csv.writer(f)
        w.writerow(['key','date','round','site','plies','hash','offset','tc'])
        for h,m,pos in raw_games(2020):
            k=key(h,AJ)
            normalized=key(dict(h,White=h.get('White','').rstrip('.'),Black=h.get('Black','').rstrip('.')),AJ)
            if k not in watched and normalized not in watched and not special.search(h.get('Site','')):continue
            t=scanner.mainline(m.decode('utf8','replace'))
            for a in dict.fromkeys([k,normalized]):
                w.writerow([a,h['Date'],h.get('Round'),h.get('Site'),len(t),hashlib.sha256(' '.join(t).encode()).hexdigest(),pos,h.get('TimeControl')])
if __name__=='__main__':main()
