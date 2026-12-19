"""Stage review decisions only. Run classical_review_sources.py first."""
import csv,re
from collections import Counter,defaultdict
from classical_review_sources import OUT,rows,pair,source

def main():
    src=defaultdict(list)
    with (OUT/'sources.csv').open(encoding='utf8') as f:
        for s in csv.DictReader(f):
            src[s['key']].append(s)
    twins=defaultdict(list)
    suspects=defaultdict(list)
    changes={}
    watch=[]
    total=0
    def add(r,reason,keep=''):
        changes[r['GameKey']]=dict(r,Decision=reason,Keep=keep)
    for row in rows():
        total+=1
        y=row['Date'][:4]
        e=row['Event']
        r={k:row[k] for k in ['Date','Event','White','Black','Result','GameKey']}
        for color in ['White','Black']:
            pre='R'+color[0].lower()+'_'
            if float(row[pre+'Before'])>=2650:
                suspects[y,e,row[color]].append(float(row[pre+'After'])-float(row[pre+'Before']))
        matches=src.get(source(r),[])
        s=matches[0] if len(matches)==1 else {}
        site=s.get('site','')
        r.update(Site=site,Round=s.get('round',''),OriginalDate=s.get('date',''),Plies=s.get('plies',''),MoveHash=s.get('hash',''))
        if y=='2000' and e=='Championship of Israel prel' and 'Kasparov, Garry' in (r['White'],r['Black']):
            add(r,'quarantine identity')
        elif ('1992'<=y<='2011' and re.search(r'\bAmber\b',e,re.I) and re.search('Monaco|Moncao|Monte Carlo|Roquebrune|Amber',site,re.I)) or (
            '2004-03-20'<=r['Date']<='2004-04-01' and site=='Monaco MNC' and e.startswith('It ') and '\\' in e):
            add(r,'exclude blindfold' if re.search('blind|aveugle',site+e,re.I) else
                'review rapid' if 'rapid' in site.lower() else 'review blitz' if 'blitz' in site.lower() else 'exclude Amber pending format')
        elif re.search(r'\bOrdix\b',e,re.I):
            add(r,'review Ordix rapid')
        elif re.search(r'\b(amber|blitz|rapid|blindfold|simul|handicap|armageddon|corr|correspondence)\b',e,re.I):
            watch.append(r)
        if s and s['hash'] and int(s['plies'])>=30:
            twins[pair(r),s['hash']].append(r)
    candidates=[]
    for group in twins.values():
        if len(group)<2:continue
        group.sort(key=lambda r:(r['Date'].endswith('07-01'),r['OriginalDate'].count('?'),-len(r['Event']),r['GameKey']))
        keep=group[0]
        for r in group[1:]:
            if r['GameKey']==keep['GameKey']:continue
            if (r['Event']!=keep['Event'] and
                (r['Date']==keep['Date'] or any('?' in x['OriginalDate'] for x in [r,keep])) and
                (int(r['Plies'])>=50 or (r['Site']==keep['Site'] and r['Site'] not in ('','?'))) and
                not any(x['GameKey'] in changes for x in group[:1]+[r])):
                add(r,'duplicate proposal',keep['GameKey'])
            else:candidates.append(dict(r,Compare=keep['GameKey']))
    def save(file,data):
        with (OUT/(file+'.csv')).open('w',encoding='utf-8-sig',newline='') as f:
            if data:
                w=csv.DictWriter(f,fieldnames=list(data[0]))
                w.writeheader()
                w.writerows(data)
    decisions=list(changes.values())
    save('proposals',decisions)
    save('other_matches',candidates)
    save('format_watch',watch)
    risks=[dict(Year=y,Event=e,Player=p,Games=len(v),Delta=round(sum(v),2)) for (y,e,p),v in suspects.items() if len(v)>=3 and sum(v)<-30]
    save('elite_losses',sorted(risks,key=lambda x:x['Delta']))
    print(total,Counter(x['Decision'] for x in decisions),len(candidates),len(watch),len(risks))
    for p in ['Karpov, Anatoly','Kasparov, Garry','Morozevich, Alexander','Botvinnik, Mikhail URS']:
        print(p,Counter(x['Decision'] for x in decisions if p in (x['White'],x['Black'])))
if __name__=='__main__':
    main()
