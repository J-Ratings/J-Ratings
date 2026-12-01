"""Source year-specific sporting countries for every annual top-20 player.

Read-only report by default. --fetch acquires cached evidence sequentially;
--apply updates website metadata only. No country guesses from modern FIDE
federations, birthplace, ethnicity, or citizenship. Raw country fields, source
revisions and unresolved player-years are retained for review.
"""
import argparse
from collections import defaultdict
import importlib.util
from pathlib import Path
import re
import time
from html import escape
from urllib.parse import urlencode, quote

spec=importlib.util.spec_from_file_location('country',Path(__file__).with_name('resolve_historical_countries.py'))
c=importlib.util.module_from_spec(spec);spec.loader.exec_module(c)
h=c.h
_german_spec=importlib.util.spec_from_file_location('german_display',Path(__file__).with_name('german_flag_display.py'))
german=importlib.util.module_from_spec(_german_spec);_german_spec.loader.exec_module(german)
OUT=h.BASE/'reference/yearly_countries'
POOLS=('classical','rapid','blitz','freestyle')


def load_entities():
    result={}
    for file in h.CACHE.glob('*.json'):
        for qid,item in h.read(file).get('entities',{}).items():
            saved=result.setdefault(qid,{})
            # Entity responses containing claims include the full property set;
            # an absent property there is known absent, not another download.
            if 'claims' in item:saved['_claims_complete']=True
            for key,value in item.items():
                if isinstance(value,dict):saved.setdefault(key,{}).update(value)
                else:saved[key]=value
    return result


def select_targets(top=20):
    targets={};coverage=[]
    for pool in POOLS:
        folder=h.ROOT/'Chess/data'/pool
        players={row['id']:row for row in h.read(folder/'players.json')}
        annual=defaultdict(dict);first={}
        for row in h.read(folder/'era_starts.json'):
            ident=row['id'];year=int(row['era'])
            first[ident]=min(first.get(ident,year),year)
            if ident not in annual[year] or row['elo']>annual[year][ident]['elo']:annual[year][ident]=row
        for year,rows in sorted(annual.items()):
            ranked=sorted(rows.values(),key=lambda r:(-r['elo'],r['id']))
            threshold=ranked[min(top,len(ranked))-1]['elo']
            for rank,row in enumerate((r for r in ranked if r['elo']>=threshold),1):
                player=players.get(row['id'])
                if not player:continue
                name=player['name']
                target=targets.setdefault(name,dict(name=name,first_year=first[row['id']],last_year=int(player['last_game'][:4]),fide_ids=[],years=[]))
                target['first_year']=min(target['first_year'],first[row['id']])
                target['last_year']=max(target['last_year'],int(player['last_game'][:4]))
                if player.get('fide_id') and str(player['fide_id']) not in target['fide_ids']:target['fide_ids'].append(str(player['fide_id']))
                target['years'].append(year)
                coverage.append(dict(pool=pool,year=year,rank=rank,name=name))
    for row in targets.values():row['years']=sorted(set(row['years']))
    return targets,coverage


def sporting_at_year(text,countries,year):
    # End/start qualifiers with the same year cannot locate a transfer within
    # that year. Keep the boundary unresolved rather than select arbitrarily.
    qid,status=c.choose_country(text,countries,year)
    if not qid:return None,status
    item=countries[qid]
    starts=h.years(item,'P571');ends=h.years(item,'P576')
    if starts and year<min(starts):return None,'country_not_yet_established'
    if ends and year>max(ends):return None,'country_no_longer_exists'
    return qid,status


def country_history(text,countries):
    """Read the Wikipedia Country field once, preserving change notes."""
    if not text or not text.strip():return dict(status='missing_wikipedia_country_field',entries=[],needs_review=True)
    lines=[line.strip() for line in text.splitlines() if line.strip()]
    entries=[]
    for line in lines:
        # One country can have several separate spells (e.g. Rubinstein's
        # Poland 1918–1926; 1930–1932). Preserve every interval.
        spans=re.findall(r'\b((?:1[6-9]|20)\d{2})\s*[–—−-]\s*((?:1[6-9]|20)\d{2})\b',line)
        if len(spans)>1 and not re.search(r'→|->',line):
            sample=int(spans[0][0])
            qid,status=c._choose_country(line,countries,sample)
            for a,b in spans:
                entries.append(dict(text=line,start=int(a),end=int(b),country_id=qid,status=status,dated=True))
            continue
        bounds=c.period(line)
        start,end=bounds or (0,9999)
        sample=start if start else (end if end<9999 else 2000)
        chain=re.split(r'\s*(?:→|->)\s*',line)
        if len(chain)>1:
            first=re.sub(r'\([^)]*\)|\[[^\]]*\]','',chain[0]).strip()
            last=re.sub(r'\([^)]*\)|\[[^\]]*\]','',chain[-1]).strip()
            successors={'Russia','Russian Federation','Ukraine','Belarus','Armenia','Azerbaijan','Georgia','Estonia','Latvia','Lithuania','Moldova','Kazakhstan','Uzbekistan','Kyrgyzstan','Tajikistan','Turkmenistan'}
            if len(chain)==2 and first in ('Soviet Union','USSR') and last in successors:
                successor,_=c._choose_country(last,countries,2000)
                if successor:
                    for country,a,b in [('Q15180',start,min(end,1991)),(successor,max(start,1992),end)]:
                        if a<=b:entries.append(dict(text=line,start=a,end=b,country_id=country,status='inferred_soviet_chain',dated=True,inferred=True))
                    continue
            entries.append(dict(text=line,start=start,end=end,country_id=None,status='unresolved_country_chain',dated=bool(bounds)))
            continue
        qid,status=c._choose_country(line,countries,sample)
        entries.append(dict(text=line,start=start,end=end,country_id=qid,status=status,dated=bool(bounds)))
    review=any(not r['country_id'] or r.get('inferred') for r in entries) or (len(entries)>1 and any(not r['dated'] for r in entries))
    status='single_country' if len(entries)==1 and entries[0]['country_id'] else 'country_changes'
    if review:status='country_history_needs_review'
    return dict(status=status,entries=entries,needs_review=review)


def history_at_year(history,year):
    entries=history['entries']
    active=[r for r in entries if r['start']<=year<=r['end']]
    if len(entries)>1 and any(not r['dated'] for r in entries):
        dated=[r for r in active if r['dated']]
        if dated and (not any(r.get('inferred') for r in dated) or year<=1991):active=dated
        else:return None,'undated_country_changes'
    if not active:return None,'gap_in_country_history'
    if any(not r.get('country_id') for r in active):return None,'unresolved_country_entry'
    unique={r['country_id'] for r in active}
    if len(unique)!=1:return None,'overlapping_country_periods'
    if any(r.get('inferred') for r in active):return next(iter(unique)),'inferred_soviet_chain'
    return next(iter(unique)),'single_country' if len(entries)==1 and not entries[0]['dated'] else 'explicit_country_period'


def british_display(fact,year):
    """Early Olympiad British teams became England in 1937.

    Scotland competed separately from 1933. Explicitly reviewed earlier
    home-nation representation can opt out of this default.
    """
    if fact.get('british_representation_documented'):return fact
    flag=fact.get('flag','');label=fact.get('country_label','')
    home=flag in ('gb-eng','gb-sct','gb-wls','gb-nir','wd-q21') or label in ('England','Scotland','Wales','Northern Ireland')
    if home and year<1937 and not (year>=1933 and (flag=='gb-sct' or label=='Scotland')):
        return {**fact,'flag':'gb','country_label':'UK'}
    return fact


def historical_state_display(fact,year):
    """Correct a sourced nationality fallback's state, never a dated transfer.

    These are provisional display associations, not extra citizenship claims.
    Czech/Slovak wartime occupation years are deliberately excluded.
    """
    if not fact.get('flag'):return fact
    flag,label=fact['flag'],fact.get('country_label','')
    if flag in german.GERMAN_FLAGS:return german.german_display(fact,year)
    if fact.get('status')=='explicit_country_period' or fact.get('basis')=='reviewed_country_period':return fact
    replacement=None
    if flag in ('at','hu','cz') and 1804<=year<=1917:
        if year<1867:replacement=('historical-austrian-empire','Austrian Empire')
        else:replacement=('historical-austria-hungary','Austria-Hungary')
    elif flag in ('cz','sk') and label in ('Czechia','Czech Republic','Slovakia') and (1919<=year<=1938 or 1946<=year<=1992):
        replacement=('cz','Czechoslovakia')
    if not replacement:return fact
    return {**fact,'flag':replacement[0],'country_label':replacement[1],
            'basis':'historical_state_display_fallback','status':'historical_state_display_fallback','inferred':True,
            'state_source':('https://austriaca.at/0xc1aa5572%200x003ecac0.pdf' if replacement[0]=='historical-austrian-empire'
                            else 'https://history.state.gov/countries/czechoslovakia/summary')}


def soviet_fallback(report,year,latest):
    """User-approved provisional rule, only for documented Soviet successors.

    Foreign transfers and unclear extra country names are excluded. A current
    Russian/Latvian/etc. flag alone is never proof of Soviet representation.
    """
    if year<1923:return None
    history=report.get('country_history',{});entries=history.get('entries',[])
    text='\n'.join(row.get('text','') for row in entries)
    if not re.search(r'\b(?:Soviet Union|USSR)\b',text,re.I):return None
    successors=['Russia','Russian Federation','Ukraine','Belarus','Armenia','Azerbaijan','Georgia','Estonia','Latvia','Lithuania',
                'Moldova','Kazakhstan','Uzbekistan','Kyrgyzstan','Tajikistan','Turkmenistan']
    if not any(re.search(r'\b'+re.escape(country)+r'\b',text,re.I) for country in successors):return None
    residue=re.sub(r'\([^)]*\)|\[[^\]]*\]','',text)
    for country in sorted(successors+['Soviet Union','USSR'],key=len,reverse=True):
        residue=re.sub(r'\b'+re.escape(country)+r'\b','',residue,flags=re.I)
    if re.search(r'[A-Za-z]',residue):return None
    # Explicit earlier exits from Soviet representation always take priority.
    for row in entries:
        if row.get('country_id')=='Q15180' and row.get('dated') and year<=1991 and not row['start']<=year<=row['end']:return None
    if year<=1991:
        return dict(flag='wd-q15180',country_label='Soviet Union',status='inferred_soviet_before_1992',
                    source=report.get('source',''),basis='soviet_successor_fallback')
    flag=latest.get('flag','')
    labels={'ru':'Russia','ua':'Ukraine','by':'Belarus','am':'Armenia','az':'Azerbaijan','ge':'Georgia','ee':'Estonia',
            'lv':'Latvia','lt':'Lithuania','md':'Moldova','kz':'Kazakhstan','uz':'Uzbekistan','kg':'Kyrgyzstan','tj':'Tajikistan','tm':'Turkmenistan'}
    if flag in labels:
        return dict(flag=flag,country_label=labels[flag],status='retained_latest_successor_after_1991',
                    source=report.get('source',''),basis='soviet_successor_fallback')
    return None


def structured_sport(item,year):
    statements=h.claims(item,'P1532')
    dated=[];undated=[]
    for row in statements:
        qualifiers=row.get('qualifiers',{})
        starts=[h.year_of(v.get('datavalue',{}).get('value')) for v in qualifiers.get('P580',[])]
        ends=[h.year_of(v.get('datavalue',{}).get('value')) for v in qualifiers.get('P582',[])]
        starts=[v for v in starts if v is not None];ends=[v for v in ends if v is not None]
        qid=h.value(row).get('id')
        if starts or ends:
            if (not starts or year>=max(starts)) and (not ends or year<=min(ends)):dated.append(qid)
        else:undated.append(qid)
    # Do not reuse an undated alternative when a dated country has expired.
    unique=set(dated) if dated else (set(undated) if len(undated)==len(statements) else set())
    return next(iter(unique)) if len(unique)==1 else None


def match_person(target,aliases,entities,previous,fetch):
    old=previous.get(target['name'])
    if old and old.get('wikidata_id') in entities:return entities[old['wikidata_id']], 'previously_matched_biography'
    ids=set(target['fide_ids'])
    exact=[item for item in entities.values() if ids.intersection(str(h.value(r)) for r in h.claims(item,'P1440'))]
    if len(exact)==1:return exact[0],'matching_official_fide_id'
    candidates=[item for item in entities.values() if h.plausible_person(target,item,aliases)]
    if len(candidates)==1:return candidates[0],'unique_name_and_lifetime'
    if not fetch:return None,'biography_not_cached_or_ambiguous'
    family,sep,given=target['name'].partition(',')
    query=(given.strip()+' '+family).strip() if sep else family
    hits=h.api(dict(action='wbsearchentities',search=query,language='en',limit=8),True).get('search',[])
    found=c.get_entities([r['id'] for r in hits],True,props='labels|aliases|claims|sitelinks',languages='en|de|fr|es|ru',sitefilter='enwiki')
    entities.update(found)
    exact=[item for item in found.values() if ids.intersection(str(h.value(r)) for r in h.claims(item,'P1440'))]
    if len(exact)==1:return exact[0],'matching_official_fide_id'
    candidates=[item for item in found.values() if h.plausible_person(target,item,aliases)]
    return (candidates[0],'unique_name_and_lifetime') if len(candidates)==1 else (None,'held_ambiguous_or_unmatched_biography')


def main(fetch=False,apply=False,top=20):
    started=time.monotonic()
    h.REQUEST_INTERVAL=10.0
    targets,coverage=select_targets(top)
    h.write(OUT/'targets.json',list(targets.values()))
    entities=load_entities()
    aliases=defaultdict(list)
    for row in h.read(h.BASE/'reference/identity_resolution/active_policy.json')['identities']:aliases[row['canonical_name'].strip()].append(row['name'])
    previous=h.read(h.OUT/'matched_players.json')
    path=OUT/'biographies.json';biographies=h.read(path) if path.exists() else {}
    countries={}
    # Country vocabulary from explicit sport/citizenship links, never from
    # arbitrary entity aliases (which can contain overlapping place names).
    country_ids={h.value(r)['id'] for item in entities.values() for prop in ('P1532','P27') for r in h.claims(item,prop) if isinstance(h.value(r),dict) and h.value(r).get('id')}
    for qid in country_ids:
        if qid in entities and entities[qid].get('labels',{}).get('en'):countries[qid]=entities[qid]
    # Flag selection is a local lookup, not another network acquisition.
    catalogue=h.read(Path(__file__).with_name('country_flag_catalogue.json'))['countries']
    catalogue.update({'England':'gb-eng','Scotland':'gb-sct','Wales':'gb-wls','Northern Ireland':'gb-nir',
                      'West Germany':'de','East Germany':'wd-q16957','Czechoslovakia':'cz'})
    for label,flag in catalogue.items():
        if not (h.ROOT/'flags'/(flag+'.svg')).exists():continue
        matches=[qid for qid,item in countries.items() if item.get('labels',{}).get('en',{}).get('value','').casefold()==label.casefold()]
        if len(matches)==1:countries[matches[0]]['_local_flag']=flag
        elif not matches:
            countries['local:'+flag+':'+label]=dict(id='local:'+flag,labels=dict(en=dict(value=label)),_local_flag=flag)
    for row in previous.values():
        qid=row.get('country_id');flag=row.get('flag')
        if qid in countries and flag and (h.ROOT/'flags'/(flag+'.svg')).exists():countries[qid].setdefault('_local_flag',flag)
    spec=importlib.util.spec_from_file_location('wiki_profiles',Path(__file__).with_name('wikipedia_country_profiles.py'))
    wiki=importlib.util.module_from_spec(spec);spec.loader.exec_module(wiki)
    spec=importlib.util.spec_from_file_location('nationality',Path(__file__).with_name('apply_cached_nationalities.py'))
    nationality=importlib.util.module_from_spec(spec);spec.loader.exec_module(nationality)
    def html_lead(html):
        parser=nationality.LeadParagraphs();parser.feed(html)
        return parser.paragraphs[0] if parser.paragraphs else ''
    profiles=wiki.collect(targets,aliases,entities,previous,biographies,match_person,h,c,fetch,started=started,html_lead=html_lead)
    results={}
    print(f'{len(targets)} priority players; applying collected country histories across recorded careers.',flush=True)
    profiles_started=time.monotonic()
    for index,(name,target) in enumerate(sorted(targets.items()),1):
        player_started=time.monotonic()
        profile=profiles[name];field=profile.get('country_field');basis=profile['match_basis']
        item=bool(profile.get('title'))
        report=dict(name=name,match_basis=basis,years={},country_field=field,source=profile.get('source',''))
        if item:
            report['country_history']=country_history(field,countries)
            if not field and profile.get('lead_text'):
                found,status=nationality.nationality_from_html('<p><b>'+escape(profile['lead_text'])+'</b></p>')
                report['intro_country_status']=status
                if found:
                    history=country_history(found['country_label'],countries)
                    if history['entries'] and history['entries'][0]['country_id']:
                        history.update(status='documented_nationality_fallback',needs_review=True)
                        report.update(country_history=history,nationality_statement=profile['lead_text'])
            # Pre-1900 rankings carry inactive players forward for five years.
            # Their flags must cover those exported ranking years as well;
            # keep last_year unchanged for biography lifetime validation.
            for year in range(target['first_year'],max(target['last_year'],max(target['years']))+1):
                country,status=history_at_year(report['country_history'],year)
                result=dict(status=status)
                if country:
                    try:flag=countries[country].get('_local_flag') or h.ensure_flag(countries[country],year,False)
                    except FileNotFoundError:flag=''
                    label=countries[country].get('labels',{}).get('en',{}).get('value','')
                    flag={'England':'gb-eng','Scotland':'gb-sct','Wales':'gb-wls','Northern Ireland':'gb-nir'}.get(label,flag)
                    if flag:
                        british=british_display(dict(flag=flag,country_label=label),year)
                        flag,label=british['flag'],british['country_label']
                        source=report.get('source','')
                        result.update(flag=flag,country_label=label,country_id=country,source=source)
                        if status=='inferred_soviet_chain':result['basis']='soviet_successor_fallback'
                        if report['country_history']['status']=='documented_nationality_fallback':
                            result.update(basis='biography_nationality',status='documented_nationality_fallback')
                    else:result['status']='flag_not_available'
                report['years'][str(year)]=result
        report.setdefault('country_history',dict(status='wikipedia_profile_not_matched',entries=[],needs_review=True))
        for year in range(target['first_year'],max(target['last_year'],max(target['years']))+1):
            report['years'].setdefault(str(year),dict(status=basis if not item else 'no_sporting_country_evidence'))
        results[name]=report
        h.write(OUT/'evidence.json',results)
        if fetch or index%100==0:
            now=time.monotonic();eta=(now-profiles_started)/index*(len(targets)-index)
            print(f'[{index}/{len(targets)}] {name}: {report["country_history"]["status"]} ({len(report["country_history"]["entries"])} country entries) | this player {wiki.duration(now-player_started)} | elapsed {wiki.duration(now-started)} | profiles ETA {wiki.duration(eta)}',flush=True)
    h.write(OUT/'country_histories.json',[dict(name=name,source=r.get('source',''),**r['country_history']) for name,r in results.items()])
    h.write(OUT/'country_changes_for_review.json',[dict(name=name,source=r.get('source',''),**r['country_history']) for name,r in results.items() if len(r['country_history']['entries'])>1 or r['country_history']['needs_review']])
    for row in coverage:
        fact=results[row['name']]['years'].get(str(row['year']),{})
        row.update(flag=fact.get('flag',''),status=fact.get('status',results[row['name']]['match_basis']))
    h.write(OUT/'coverage.json',coverage)
    missing=[r for r in coverage if not r['flag']]
    h.write(OUT/'unresolved.json',missing)
    summary=dict(top_per_year=top,profiles=len(targets),player_year_slots=len(coverage),resolved_slots=len(coverage)-len(missing),unresolved_slots=len(missing),ratings_changed=False,website_changed=apply)
    if apply:apply_evidence(results)
    summary['elapsed_seconds']=round(time.monotonic()-started,1)
    h.write(OUT/'summary.json',summary);print(summary,flush=True)
    print(f'Completed | total elapsed {wiki.duration(time.monotonic()-started)}',flush=True)


def apply_evidence(results):
    reviewed_path=Path(__file__).with_name('reviewed_country_histories.json')
    reviewed=h.read(reviewed_path) if reviewed_path.exists() else []
    reviewed_by_name={}
    for entry in reviewed:
        for name in entry['names']:reviewed_by_name.setdefault(name,[]).append(entry)
    labels_path=h.ROOT/'Chess/historical-countries.js'
    import json
    existing=labels_path.read_text(encoding='utf-8') if labels_path.exists() else ''
    labels=json.loads(existing.split(' = ',1)[1].strip().rstrip(';')) if ' = ' in existing else {}
    for report in results.values():
        for fact in report['years'].values():
            if fact.get('flag'):labels[fact['flag']]=fact['country_label']
    h.write_text(labels_path,'/* Generated historical country labels. */\nwindow.ChessHistoricalCountries = '+json.dumps(labels,ensure_ascii=False)+';\n')
    fallbacks={}
    for pool in POOLS:
        folder=h.ROOT/'Chess/data'/pool
        # Live player metadata was not changed by this exporter. It also lets
        # us recover flags cleared by the previous unresolved-period behaviour.
        baseline_path=folder/'players.json'
        baseline_rows=h.read(baseline_path) if baseline_path.exists() else []
        if isinstance(baseline_rows,dict):baseline_rows=baseline_rows.get('players',[])
        baseline={row['name']:row for row in baseline_rows if isinstance(row,dict) and row.get('name')}
        for file in [folder/'era_starts.json']+list((folder/'snapshots').glob('*.json')):
            payload=h.read(file);rows=payload if isinstance(payload,list) else payload.get('players',[])
            changed=False
            for row in rows:
                if not isinstance(row,dict) or not row.get('name'):continue
                raw_year=row.get('era') or row.get('year') or file.stem[:4]
                try:year=int(str(raw_year)[:4])
                except ValueError:continue
                report=results.get(row['name'],{})
                fact=report.get('years',{}).get(str(year),{})
                # Explicit user-reviewed corrections can supersede cached source periods.
                overrides=[entry for entry in reviewed_by_name.get(row['name'],[])
                    if entry.get('override_sourced_period') and entry['start']<=year<=entry['end']
                    and (entry.get('scope')!='year_start' or 'era' in row)]
                if len(overrides)==1:fact={}
                if not fact.get('flag') or fact.get('status')!='explicit_country_period':
                    candidates=[entry for entry in reviewed_by_name.get(row['name'],[]) if entry['start']<=year<=entry['end']
                        and (entry.get('scope')!='year_start' or 'era' in row)]
                    if len(candidates)==1:
                        entry=candidates[0]
                        fact=dict(flag=entry['flag'],country_label=entry['country'],source=entry['source'],
                            basis=entry.get('basis','reviewed_country_period'),status=entry.get('basis','reviewed_country_period'),inferred=entry.get('inferred',False))
                        labels[entry['flag']]=entry['country']
                if not fact.get('flag') and row.get('flag') and row.get('historical_country_basis')=='biography_nationality':
                    fact=dict(flag=row['flag'],country_label=row.get('historical_country_label',''),
                              source=row.get('historical_country_source',''),basis='biography_nationality',status='documented_nationality_fallback')
                fact=historical_state_display(british_display(fact,year),year)
                if fact.get('flag'):labels[fact['flag']]=fact['country_label']
                inferred=bool(fact.get('inferred'))
                if not fact.get('flag'):
                    fallback=soviet_fallback(report,year,baseline.get(row['name'],{}))
                    if fallback and (h.ROOT/'flags'/(fallback['flag']+'.svg')).exists():
                        fact=fallback;inferred=True
                        labels[fact['flag']]=fact['country_label']
                        fallbacks[(pool,row['name'],year)]=dict(pool=pool,name=row['name'],year=year,flag=fact['flag'],
                            status=fact['status'],source=fact['source'])
                successor_flags={'ru','ua','by','am','az','ge','ee','lv','lt','md','kz','uz','kg','tj','tm'}
                flag=fact.get('flag') or row.get('flag') or baseline.get(row['name'],{}).get('flag')
                dated=(fact.get('flag') and fact.get('status')=='explicit_country_period') or (not fact.get('flag') and row.get('country_resolution')=='explicit_country_period' and row.get('historical_country_basis')=='year_specific_sporting_country')
                if 1923<=year<=1991 and flag in successor_flags and not dated:
                    fact=dict(flag='wd-q15180',country_label='Soviet Union',status='post_soviet_flag_before_1992',
                        basis='post_soviet_display_fallback',source=fact.get('source') or row.get('historical_country_source',''))
                    inferred=True;labels['wd-q15180']='Soviet Union'
                    fallbacks[(pool,row['name'],year)]=dict(pool=pool,name=row['name'],year=year,flag=fact['flag'],status=fact['status'],source=fact['source'])
                if not fact:continue
                if not fact.get('flag'):
                    if not row.get('flag') and baseline.get(row['name'],{}).get('flag'):
                        previous=baseline[row['name']]
                        for key in ('flag','federation','historical_country_label','historical_country_source','historical_country_year','historical_country_basis'):
                            row.pop(key,None)
                            if key in previous:row[key]=previous[key]
                    row.update(country_resolution=fact['status'],country_history_pending=True)
                    changed=True
                    continue
                row.update(flag=fact.get('flag',''),historical_country_label=fact.get('country_label',''),
                    historical_country_source=fact.get('source',''),historical_country_year=year,
                    historical_country_basis=fact.get('basis','soviet_successor_fallback' if inferred else 'year_specific_sporting_country'),country_resolution=fact['status'])
                if fact.get('state_source'):row['historical_country_state_source']=fact['state_source']
                else:row.pop('historical_country_state_source',None)
                # A modern federation code must not contradict the dated flag.
                row['federation']=''
                if inferred or fact.get('basis') in ('biography_nationality','soviet_successor_fallback','post_soviet_display_fallback'):row['country_history_pending']=True
                else:row.pop('country_history_pending',None)
                changed=True
            if changed:h.write(file,payload)
    h.write_text(labels_path,'/* Generated historical country labels. */\nwindow.ChessHistoricalCountries = '+json.dumps(labels,ensure_ascii=False)+';\n')
    h.write(h.ROOT/'Chess/pipeline_data/reference/yearly_countries/soviet_fallback_report.json',list(fallbacks.values()))
    print(f'Soviet fallback: {len(fallbacks)} player/pool/year combinations; documented dated flags retain priority.',flush=True)


def apply_british_display_only():
    """Apply this display correction without applying other pending reviews."""
    changed_rows=0
    for pool in POOLS:
        folder=h.ROOT/'Chess/data'/pool
        for file in [folder/'era_starts.json']+list((folder/'snapshots').glob('*.json')):
            payload=h.read(file);rows=payload if isinstance(payload,list) else payload.get('players',[])
            changed=False
            for row in rows:
                if not isinstance(row,dict):continue
                try:year=int(str(row.get('era') or row.get('year') or file.stem[:4])[:4])
                except ValueError:continue
                prior=dict(flag=row.get('flag',''),country_label=row.get('historical_country_label',''))
                fact=british_display(prior,year)
                if fact==prior:continue
                row.update(flag=fact['flag'],historical_country_label=fact['country_label'],federation='')
                changed=True;changed_rows+=1
            if changed:h.write(file,payload)
    print(f'British historical display: corrected {changed_rows} rows; other metadata and ratings unchanged.')


if __name__=='__main__':
    parser=argparse.ArgumentParser();parser.add_argument('--fetch',action='store_true');parser.add_argument('--apply',action='store_true');parser.add_argument('--top',type=int,default=20)
    parser.add_argument('--cached-apply',action='store_true')
    parser.add_argument('--british-only',action='store_true')
    args=parser.parse_args()
    if args.british_only:apply_british_display_only()
    elif args.cached_apply:
        path=OUT/'applied_evidence.json'
        if path.exists():apply_evidence(h.read(path))
    else:
        main(args.fetch,args.apply,args.top)
        if args.apply:h.write(OUT/'applied_evidence.json',h.read(OUT/'evidence.json'))
