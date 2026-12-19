"""Capture only dated ranges for round interpolation. Never infer an end from a start."""
import re,html,csv,datetime,calendar
from calendar_fetch import get,folder
from calendar_sources import C,read
def parse(s):
    s=re.sub(r'(\d+)(st|nd|rd|th)\b',r'\1',s)
    m=re.fullmatch(r'(\d{1,2})(?: ([A-Za-z]+))?(?: (\d{4}))? - (\d{1,2}) ([A-Za-z]+) (\d{4})',s)
    if not m:return
    a,m1,y1,b,m2,y2=m.groups()
    month=list(calendar.month_name)
    d=datetime.date(int(y1 or y2), month.index(m1 or m2),int(a))
    e=datetime.date(int(y2),month.index(m2),int(b))
    if 1<=(e-d).days<=70:return d,e
def main():
    target=C/'bounds.csv'
    seen={r['Event'] for r in read(target)} if target.exists() else set()
    with target.open('a',encoding='utf8',newline='') as f:
        w=csv.writer(f)
        if not f.tell():w.writerow(['Event','Start','End','URL','Text'])
        for q in sorted(folder.glob('*.csv')):
            if q.stem in seen or 'olm' in q.stem or 'olw' in q.stem:continue
            rows=list(read(q))
            if sum('?' in x['Date'] for x in rows)<max(3,len(rows)//5):continue
            path=rows[0]['Path'].replace('/games/','/').replace('.pgn','.html')
            try:
                data=get(path).decode('latin1')
                part=html.unescape(re.sub('<[^>]*>', ' ',data[data.index('Dates:'):][:520]))
                s=' '.join(part.split('City:')[0].split('Dates:')[1].split())
                a,b=parse(s) or ('','')
                w.writerow([q.stem,a,b,'https://www.olimpbase.org/'+path,s[:80]])
                f.flush()
            except Exception as e:print(q.stem,e)
if __name__=='__main__':main()
