"""Refine the pre-1920 candidates using conservative name and event checks.
No games are imported and no identity aliases are added.
"""
from pathlib import Path
from collections import defaultdict, Counter
from functools import lru_cache
import csv, json, re, time, importlib.util
ROOT=Path(__file__).resolve().parents[2]
spec=importlib.util.spec_from_file_location('comparison',ROOT/'scripts/chess/compare_pre1920_sources.py')
c=importlib.util.module_from_spec(spec);spec.loader.exec_module(c)
BASE=c.BASE;OUT=c.OUT/'report'

def parts(name):
    if ',' not in name:return None
    family,given=name.split(',',1)
    return c.a.r.normalized(family),tuple(c.a.r.normalized(given).split())

def compatible(a,b):
    pa,pb=parts(a),parts(b)
    if not pa or not pb or pa[0]!=pb[0]:return False
    # Expanded given names and initials are review evidence, never an identity merge.
    av,bv=pa[1],pb[1]
    if not av or not bv:return False
    short,long=sorted((av,bv),key=len)
    return all(any(x==y or (len(x)==1 and y.startswith(x)) or (len(y)==1 and x.startswith(y)) for y in long) for x in short)

def main():
    start=time.monotonic()
    with (OUT/'candidate_new_games.csv').open(encoding='utf-8-sig',newline='') as f:incoming=list(csv.DictReader(f))
    source=BASE/'source/Ajedrez Data - OTB.pgn'
    receipt=json.loads((BASE/'imports/pgnmentor/audit/ajedrez_scan_receipt.json').read_text(encoding='utf-8'))
    if receipt['source_bytes']!=source.stat().st_size or receipt['source_mtime_ns']!=source.stat().st_mtime_ns:raise RuntimeError('Ajedrez cache is stale; rerun initial comparison.')
    by_family_year=defaultdict(list);by_family=defaultdict(list)
    paths=[BASE/'imports/pgnmentor/audit/ajedrez_historical_headers.csv',BASE/'imports/pgnmentor/compiled_with_players/accepted_games.csv']
    for path in paths:
        if not path.exists():continue
        with path.open(encoding='utf-8-sig',newline='') as f:
            for r in csv.DictReader(f):
                if not r.get('Date','')[:4].isdigit() or int(r['Date'][:4])>=1920:continue
                w,b=parts(r['White']),parts(r['Black'])
                if w and b:
                    by_family_year[w[0],b[0],r['Date'][:4]].append(r)
                    by_family[w[0],b[0]].append(r)
    special=re.compile(r'\b(?:sim(?:ul\w*)?|blindf\w*|odds|consultation|exhibition|cable|correspondence|rapid|blitz|handicap)\b',re.I)
    fields=list(incoming[0]) if incoming else []
    for r in incoming:
        w,b=parts(r['White']),parts(r['Black'])
        candidates=by_family_year.get((w[0],b[0],r['Date'][:4]),[]) if w and b else []
        matched=[x for x in candidates if compatible(r['White'],x['White']) and compatible(r['Black'],x['Black'])]
        event=special.search(r['Event'])
        reason='';status='candidate_still_unmatched'
        if event:status='exclude_special_event';reason=event[0]
        elif matched:status='possible_existing_game_name_or_score_variant';reason='Same year and compatible player names; compare moves before adding'
        elif candidates:status='review_same_surnames_year';reason='Same surnames/year; given names differ or are unresolved'
        elif w and b:
            nearby=[x for x in by_family.get((w[0],b[0]),[]) if compatible(r['White'],x['White']) and compatible(r['Black'],x['Black']) and abs(int(x['Date'][:4])-int(r['Date'][:4]))<=1]
            if nearby:status='review_possible_date_error';matched=nearby;reason='Compatible names in an adjacent year'
        if status=='candidate_still_unmatched' and ('\ufffd' in r['White']+r['Black'] or not w or not b or any(len(x)==1 for x in w[1]+b[1])):
            status='review_incomplete_player_names';reason='Initials or unstructured names need identity checks'
        if status=='candidate_still_unmatched' and re.search(r'\b(casual\w*|free|offhand|friendly)\b',r['Event'],re.I):
            status='review_casual_event';reason='Casual/friendly game needs inclusion-policy review'
        r.update(review_status=status,reason=reason,evidence=json.dumps([{k:x.get(k,'') for k in ('source_file','source_game','Date','White','Black','Round','Result','plies','move_hash')} for x in matched[:8]],ensure_ascii=False))
    # Remove copies across the downloaded archives from the remaining shortlist.
    wanted={(r['source_file'],int(r['source_game'])):r for r in incoming if r['review_status']=='candidate_still_unmatched'}
    seen=defaultdict(list)
    for file in sorted({r['source_file'] for r in wanted.values()}):
        for raw in c.a.records(c.OUT/file,minimum_year=1,before_year=1920):
            r=wanted.get((file,raw['source_game']))
            if r is None:continue
            key=(raw['move_hash'],raw.get('FEN',''))
            copies=[x for x in seen[key] if compatible(r['White'],x['White']) and compatible(r['Black'],x['Black']) and c.a.equivalent(raw,x)]
            if copies:
                r['review_status']='duplicate_within_downloads'
                r['reason']='Same moves, compatible players, date/result/round as another candidate'
                r['evidence']=json.dumps([{k:x[k] for k in ('source_file','source_game','Date','White','Black')} for x in copies],ensure_ascii=False)
            else:
                raw['source_file']=file;seen[key].append(raw)
    fields+=['review_status','reason','evidence']
    c.write(OUT/'candidate_review.csv',incoming,fields)
    remaining=[r for r in incoming if r['review_status']=='candidate_still_unmatched']
    c.write(OUT/'remaining_candidates.csv',remaining,fields)
    counts=Counter(r['review_status'] for r in incoming)
    print(f'Reviewed {len(incoming):,} initial candidates in {time.monotonic()-start:.1f}s.')
    for k,v in sorted(counts.items()):print(k,v)
    years=Counter(r['Date'][:3]+'0s' for r in remaining)
    print('Remaining by decade:',dict(sorted(years.items())))
    names=Counter(n for r in remaining for n in (r['White'],r['Black']))
    print('Most represented remaining names:',names.most_common(15))
    summary=dict(initial=len(incoming),review_counts=dict(counts),remaining_by_decade=dict(sorted(years.items())),ratings_changed=False,note='Unmatched candidates are not confirmed additions. Same-player/year flags are review proposals, not automatic duplicate decisions.')
    (OUT/'candidate_review_summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    print('Report:',OUT/'candidate_review.csv')
if __name__=='__main__':main()
