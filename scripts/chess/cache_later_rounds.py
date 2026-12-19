"""Cache original dates and rounds without using the rating engine or network."""
from classical_review_sources import OUT,rows,source,AJ,raw_games,key
import csv
def build():
    wanted={source(r) for r in rows() if r['Date']>='2000'}
    with (OUT/'later_rounds.csv').open('w',encoding='utf8',newline='') as f:
        w=csv.writer(f)
        w.writerow(['GameKey','OriginalDate','Round','Site'])
        for h,m,pos in raw_games(2020):
            if h['Date'][:4]<'2000':continue
            k=key(h,AJ)
            if k not in wanted:
                k=key(dict(h,White=h.get('White','').rstrip('.'),Black=h.get('Black','').rstrip('.')),AJ)
            if k in wanted:w.writerow([k,h['Date'],h.get('Round'),h.get('Site')])
if __name__=='__main__':build()
