"""Review July placeholders without changing ratings. Keep uncertain links separate."""
from pathlib import Path
import csv, re
from collections import Counter,defaultdict
p=Path("Chess/pipeline_data/reports/integrity")
def read(f):
 with f.open(encoding='utf-8-sig',newline='') as h: yield from csv.DictReader(h)
def key(k):return k.split('|identity:')[0]

# Open Olympiads only. Restrict to explicit city and section, never a bare city.
EVENTS = {
 1950: ('Dubrovnik','0820','0911'),1952: ('Helsinki','0809','0831'),
 1954: ('Amsterdam','0904','0925'),1956: ('Moscow|Moskou','0831','0925'),
 1958: ('Munich|Munchen','0930','1023'),1960: ('Leipzig','1026','1109'),
 1962: ('Varna','0915','1010'),1964: ('Tel Aviv','1102','1125'),
 1966: ('La Habana|Havana','1023','1120'),1968: ('Lugano','1017','1107'),
 1970: ('Siegen','0905','0927'),1972: ('Skopje','0918','1013'),
 1974: ('Nice','0606','0630'),1976: ('Haifa','1026','1110'),
 1978: ('Buenos Aires','1025','1112'),1980: ('Malta','1120','1206'),
 1982: ('Luzern','1029','1116'),1984: ('Thessaloniki','1118','1205'),
 1986: ('Dubai','1114','1202'),1988: ('Thessaloniki','1112','1130'),
 1990: ('Novi Sad','1116','1204'),1992: ('Manila','0607','0625'),
 1994: ('Moscow|Moskou','1130','1215'),1996: ('Yerevan|Erevan','0915','1002'),
 1998: ('Elista','0926','1013')
}
def olympiad(y,e):
 if int(y) not in EVENTS:return
 city,a,b=EVENTS[int(y)]
 if not re.fullmatch(r'(?:'+city+r') (?:olm|ol \(Men\))(?: (?:fin-[A-Z]|prel|qual-[A-Z]|Siegen GER))?',e,re.I):return
 return (f'{y}-{a[:2]}-{a[2:]}',f'{y}-{b[:2]}-{b[2:]}',f'https://www.olimpbase.org/{y}/{y}in.html')
def main():
 calendar=p/'calendar'/'overlay.csv'
 scheduled={r['Seq'] for r in read(calendar) if r['Date'].endswith('-07-01')} if calendar.exists() else set()
 july={}
 total=Counter()
 for r in read(p/'candidate_ratings.csv'):
  d=r['Date'];y=int(d[:4])
  total['games']+=1;total['pre2000']+=int(y<2000)
  if d.endswith('-07-01'):
   total['july']+=1;total['pre2000july']+=int(y<2000)
   if r['ReviewID'].startswith('archive-'):july[r['ReviewID'].split('-')[-1]]=(d[:4],r['Event'])
 wanted={}
 for r in read(p/'history.csv'):
  if r['Seq'] in july:wanted[key(r['GameKey'])]=None
 for path in [p.parent/'tournament_sources.csv',p.parent/'classical_review_2019'/'later_rounds.csv',p/'elite_source.csv',p/'extra.csv']:
  for r in read(path):
   k=key(r.get('GameKey') or r['key'])
   if k not in wanted:continue
   v=r.get('OriginalDate') or r.get('date')
   if v:wanted[k]=v if wanted[k] in (None,v) else 'ambiguous'
 proposals=[];exceptions=[];reasons=Counter()
 stats=Counter();groups=defaultdict(Counter)
 for r in read(p/'history.csv'):
  if r['Seq'] not in july:continue
  y,e=july[r['Seq']];v=wanted[key(r['GameKey'])]
  if r['Seq'] in scheduled:kind='Scheduled'
  elif not v or v=='ambiguous':kind='Unlinked'
  elif v[5:7] in ['??','00']:kind='NoMonth'
  elif v[:7]!=y+'.07':kind='Conflict'
  elif v[8:] in ['??','00']:kind='JulyDayUnknown'
  elif v[8:]=='01':kind='JulyFirst'
  else:kind='Conflict'
  if kind=='Conflict':
   reasons['year' if y!=v[:4] else 'other month' if v[5:7]!='07' else 'July day']+=1
   exceptions.append([r['Seq'],y,e,v])
  window=olympiad(y,e)
  if window:
   a,b,url=window
   level='Month' if a[:7]==b[:7] else 'Window'
   if kind!='NoMonth' or v[:4]!=y:level='Review '+kind
   proposals.append([r['Seq'],y,e,v,level,a,b,url])
  stats[kind]+=1;groups[y,e][kind]+=1
 print(total,stats,len(groups),reasons)
 print(Counter(x[4] for x in proposals),Counter(x[1] for x in proposals if x[4]=='Month'))
 assert len(july)==sum(stats.values())
 for file,header,rows in [('july_olympiads','ArchiveSeq Year Event SourceDate Status Start End Source',proposals),('july_conflicts','ArchiveSeq Year Event SourceDate',exceptions)]:
  with (p/(file+'.csv')).open('w',newline='',encoding='utf-8-sig') as f:
   w=csv.writer(f);w.writerow(header.split());w.writerows(rows)
 with (p/'july_events.csv').open('w',newline='',encoding='utf-8-sig') as f:
  w=csv.writer(f);ks=['NoMonth','Unlinked','JulyDayUnknown','JulyFirst','Conflict','Scheduled'];w.writerow(['Year','Event','Games']+ks)
  for (y,e),c in sorted(groups.items(),key=lambda i:-i[1]['NoMonth']):w.writerow([y,e,sum(c.values())]+[c[k] for k in ks])
if __name__=='__main__':main()
