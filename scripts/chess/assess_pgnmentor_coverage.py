"""Download the player catalogue and assess pre-2020 coverage. No live writes."""
from collections import Counter,defaultdict
from functools import lru_cache
import csv
from datetime import datetime,timezone
import hashlib
import html
import importlib.util
import json
from pathlib import Path
import re
import time
from urllib.error import HTTPError

ROOT=Path(__file__).resolve().parents[2];BASE=ROOT/'Chess/pipeline_data'
def module(name,file):
    spec=importlib.util.spec_from_file_location(name,ROOT/'scripts/chess'/file)
    value=importlib.util.module_from_spec(spec);spec.loader.exec_module(value);return value
d=module('downloads','download_historical_players.py')
a=module('audit','audit_pgnmentor_import.py')
middle=module('middle','audit_middle_names.py')
OUT=BASE/'imports/pgnmentor/catalogue_assessment'
TAG=re.compile(r'^\[(\w+)\s+"(.*)"\]\s*$')

def catalogue(page):
    result={}
    for row in re.findall(r'<tr\b[^>]*>(.*?)</tr>',page,re.S|re.I):
        link=re.search(r'href=["\x27](players/([a-zA-Z0-9_-]+)\.(?:zip|pgn))["\x27]',row,re.I)
        if not link:continue
        cells=re.findall(r'<td\b[^>]*>(.*?)</td>',row,re.S|re.I)
        label=html.unescape(re.sub('<[^>]+>',' ',cells[-1] if cells else row))
        match=re.search(r'(.+?),\s*([\d,]+)\s+games',label,re.S)
        if not match:continue
        result[link[2]]=dict(collection=link[2],name=' '.join(match[1].split()),listed_games=int(match[2].replace(',','')),
                                  url=d.d.urljoin(d.d.INDEX,link[1]))
    return [result[k] for k in sorted(result)]

def write(path,rows,fields):
    with path.open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.DictWriter(f,fieldnames=fields,extrasaction='ignore');w.writeheader();w.writerows(rows)

def records(path):
    headers={};moves=[]
    with path.open(encoding='utf-8-sig',errors='replace') as f:
        for line in f:
            match=TAG.match(line.strip()) if line.lstrip().startswith('[') else None
            if match and match[1]=='Event':
                if headers:yield headers,''.join(moves)
                headers={};moves=[]
            if match:headers.setdefault(match[1],match[2])
            else:moves.append(line)
        if headers:yield headers,''.join(moves)

@lru_cache(maxsize=200000)
def name_key(name):
    text=re.sub(r'\s*\((?:wh|bl)\)\s*$','',name,flags=re.I)
    # Keep digits: suffixes may deliberately identify namesakes.
    digits=' '.join(re.findall(r'\d+',text))
    return a.r.token_key(text)+(' #'+digits if digits else '')

def fingerprint(h,moves):
    # Exact records only. Different date precision or name variants remain
    # separate until identity-aware reconciliation; counts are not unique-game proof.
    tokens=a.scanner.mainline(moves)
    if len(tokens)<20:return None
    value=[name_key(h.get('White','')),name_key(h.get('Black','')),h.get('Date',''),h.get('Result',''),
           h.get('Variant','Standard') or 'Standard',h.get('FEN',''),' '.join(tokens)]
    return hashlib.sha256(json.dumps(value,separators=(',',':')).encode()).hexdigest()

def main(plan_only=False):
    OUT.mkdir(parents=True,exist_ok=True);raw=OUT/'raw';raw.mkdir(exist_ok=True)
    cached=BASE/'imports/pgnmentor/download_index.html'
    page=cached.read_text(encoding='utf-8') if plan_only and cached.exists() else d.fetch(d.d.INDEX).decode('utf-8',errors='replace')
    entries=catalogue(page)
    if not entries:raise ValueError('No collections parsed; catalogue format may have changed')
    print(f'{len(entries)} collections, {sum(x["listed_games"] for x in entries):,} listed game records before overlaps.',flush=True)
    if plan_only:return
    write(OUT/'catalogue.csv',entries,['collection','name','listed_games','url'])
    manifest_path=OUT/'download_manifest.json'
    manifest=json.loads(manifest_path.read_text(encoding='utf-8')) if manifest_path.exists() else {'files':{}}
    paths=[];failed=[]
    for i,entry in enumerate(entries,1):
        stem=entry['collection']
        locations=[raw/(stem+'.pgn'),BASE/'imports/pgnmentor/player_collections/raw'/(stem+'.pgn'),
                   BASE/'imports/pgnmentor/comparisons/name_consistency'/(stem+'.pgn')]
        if stem=='Spassky':locations.append(BASE/'imports/pgnmentor/comparisons/spassky/Spassky.pgn')
        path=next((p for p in locations if p.exists()),None)
        try:
            if path is None:
                time.sleep(2)
                data=d.d.pgn_payload(d.fetch(entry['url']))
                path=raw/(stem+'.pgn');temp=path.with_suffix('.pgn.part');temp.write_bytes(data);temp.replace(path)
                action='downloaded'
            else:action='reused'
            data=path.read_bytes()
            if not d.d.valid_pgn(data):raise ValueError('Existing download is invalid; preserved')
            digest=hashlib.sha256(data).hexdigest();previous=manifest['files'].get(stem,{})
            if previous.get('sha256') and previous['sha256']!=digest:raise ValueError('Cached checksum changed; preserved')
            paths.append((entry,path))
            manifest['files'][stem]=dict(path=str(path.relative_to(BASE)),sha256=digest,status='complete')
            print(f'[{i}/{len(entries)}] {action}: {stem}',flush=True)
        except Exception as e:
            failed.append(stem);manifest['files'][stem]=dict(status='failed',error=str(e))
            print(f'FAILED {stem}: {e}',flush=True)
            if isinstance(e,HTTPError) and e.code in (403,429):
                manifest_path.write_text(json.dumps(manifest,indent=2),encoding='utf-8');raise
        manifest['updated_at']=datetime.now(timezone.utc).isoformat()
        manifest_path.write_text(json.dumps(manifest,indent=2),encoding='utf-8')
    if failed:raise RuntimeError('Incomplete downloads; rerun to resume: '+', '.join(failed))
    print('Downloads complete. Assessing both players in every pre-2020 record.',flush=True)
    seen=set();counts=Counter();raw_names=defaultdict(Counter);last={};year_counts=Counter();subject_stats=[]
    totals=Counter()
    for i,(entry,path) in enumerate(paths,1):
        local=Counter();local_subject=Counter()
        label_tokens=set(a.r.normalized(entry['name']).split())
        for h,moves in records(path):
            totals['raw_collection_records']+=1;date=h.get('Date','')
            if not date[:4].isdigit():totals['undated_records']+=1;continue
            if int(date[:4])>=2020:totals['post2019_records']+=1;continue
            totals['pre2020_records_before_overlap_removal']+=1;local['pre2020_records']+=1
            for side in ('White','Black'):
                n=h.get(side,'');words=set(a.r.normalized(n).split())
                if words==label_tokens:local_subject[n]+=1
            key=fingerprint(h,moves)
            if key is None:totals['short_or_incomplete_records_held']+=1;continue
            if key in seen:totals['exact_record_copies_excluded']+=1;continue
            seen.add(key);totals['distinct_exact_record_fingerprints']+=1
            year_counts[date[:3]+'0s']+=1
            if re.fullmatch(r'\d{4}\.\d{2}\.\d{2}',date) and '.00' not in date:totals['complete_date_records']+=1
            if h.get('Result','') not in ('1-0','0-1','1/2-1/2'):totals['unknown_result_records']+=1
            if h.get('FEN') or h.get('SetUp')=='1' or h.get('Variant','').lower() not in ('','standard','chess'):totals['nonstandard_setup_records']+=1
            if re.search(r'\b(blitz|rapid|simul\w*|blindfold|odds|internet|online)\b',h.get('Event',''),re.I):totals['special_or_nonclassical_event_records']+=1
            for n in set((h.get('White',''),h.get('Black',''))):
                if not n or re.fullmatch(r'[\s.Nn]+',n):continue
                name=name_key(n);counts[name]+=1;raw_names[name][n]+=1;last[name]=max(last.get(name,''),date)
        subject_stats.append(dict(collection=entry['collection'],label=entry['name'],pre2020_records=local['pre2020_records'],exact_label_names=json.dumps(dict(local_subject),ensure_ascii=False)))
        if i%25==0:print(f'Analysed {i}/{len(paths)} collections.',flush=True)
    name_rows=[dict(name_form=k,display_name=raw_names[k].most_common(1)[0][0],records=v,last_game=last[k],raw_variants=len(raw_names[k]),
                    eligible_by_count=v>=(10 if last[k]<'1950' else 50)) for k,v in counts.most_common()]
    write(OUT/'observed_name_forms.csv',name_rows,['name_form','display_name','records','last_game','raw_variants','eligible_by_count'])
    write(OUT/'collection_coverage.csv',subject_stats,['collection','label','pre2020_records','exact_label_names'])
    # Compare prominent existing profiles without silently treating initials or
    # missing patronymics as established identity matches.
    parts_index=defaultdict(set)
    for key in counts:
        name=raw_names[key].most_common(1)[0][0]
        for family,first,mids in middle.parts(name):parts_index[(family,first)].add((key,mids))
    players=json.loads((ROOT/'Chess/data/classical/players.json').read_text(encoding='utf-8'))
    if isinstance(players,dict):players=players['players']
    eras=json.loads((ROOT/'Chess/data/classical/era_starts.json').read_text(encoding='utf-8'))
    historical_strength={}
    for row in eras:
        if int(row['era'])<2020:
            historical_strength[row['id']]=max(historical_strength.get(row['id'],0),row['elo'])
    prominent=sorted([p for p in players if p['id'] in historical_strength],
                     key=lambda p:-historical_strength[p['id']])[:200]
    comparison=[]
    for player in prominent:
        key=name_key(player['name']);matches={key} if key in counts else set();kind='exact_normalized_name' if matches else 'not_found'
        if not matches:
            for family,first,mids in middle.parts(player['name']):
                for other,other_mids in parts_index.get((family,first),set()):
                    if middle.compatible(mids,other_mids):matches.add(other)
            if matches:kind='compatible_full_name_candidates'
        comparison.append(dict(name=player['name'],peak=player.get('peak'),current_games=player.get('games'),
            name_match_status=kind,mentor_record_estimate=sum(counts[k] for k in matches),
            mentor_name_forms='; '.join(sorted(matches)),note='Counts are not like-for-like: current games may include post-2019 games; candidate name matches require identity validation.'))
    write(OUT/'prominent_player_coverage.csv',comparison,['name','peak','current_games','name_match_status','mentor_record_estimate','mentor_name_forms','note'])
    summary=dict(catalogue_collections=len(entries),listed_collection_records=sum(e['listed_games'] for e in entries),
        game_record_counts=dict(totals),pre2020_by_decade=dict(sorted(year_counts.items())),observed_normalized_name_forms=len(counts),
        name_forms_meeting_listing_count=sum(row['eligible_by_count'] for row in name_rows),
        prominent_200_name_matches=dict(Counter(x['name_match_status'] for x in comparison)),
        prominence_basis='Highest exported year-start rating before 2020; excludes profiles that only appear from 2020 onward.',
        prominent_profiles_without_full_name_match=[x['name'] for x in comparison if x['name_match_status']=='not_found'],
        ratings_changed=False,aliases_changed=False,
        limitations=['Distinct fingerprints are an estimate, not a proven unique-game count: differing dates and substantive name variants remain separate.',
                     'Observed name forms include opponents; they are not a verified count of distinct people.',
                     'Name matching does not prove identity, particularly for namesakes. Initial-only current profiles may appear unmatched.',
                     'Historical foundation assessment covers games dated before 2020; complete downloaded careers remain preserved.',
                     'Special events, nonstandard setups and incomplete results are reported, not silently assumed to be Classical.',
                     'This assessment does not import data or establish reuse permission.'])
    (OUT/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    print(json.dumps(summary,indent=2));print('Reports:',OUT,flush=True)

if __name__=='__main__':
    import argparse
    parser=argparse.ArgumentParser();parser.add_argument('--plan-only',action='store_true')
    main(parser.parse_args().plan_only)
