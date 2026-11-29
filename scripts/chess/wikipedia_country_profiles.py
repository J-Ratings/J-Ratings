"""Batch Wikipedia biographies, preserving raw infobox country evidence.

No per-person Wikidata searches or country-property downloads. Candidate page
titles are only suggestions: accept an existing biography binding, matching
FIDE ID, or a matching full name plus chess biography and compatible birth.
"""
import hashlib
import re
import time
import unicodedata
from urllib.parse import urlencode, quote


def normal_name(name):
    text=unicodedata.normalize('NFKD',name.translate(str.maketrans({'ł':'l','Ł':'L','đ':'d','Đ':'D','ø':'o','Ø':'O','æ':'ae','Æ':'Ae','œ':'oe','Œ':'Oe','ß':'ss','ð':'d','Ð':'D','þ':'th','Þ':'Th'}))).encode('ascii','ignore').decode()
    return re.sub(r'([aAoOuU])[eE]',r'\1',text)


def compatible_name(a,b,h):
    return h.compatible_name(normal_name(a),normal_name(b))


def person_key(name,h):
    return h.key(normal_name(name))


def template_fields(text):
    """Read the first infobox, splitting only at its top-level pipes."""
    match=re.search(r'\{\{\s*infobox(?:\b|_)',text,re.I)
    if not match:return {}
    start=match.end();depth=1;links=0;parts=[];mark=start;i=start
    while i<len(text):
        token=text[i:i+2]
        if token=='{{':depth+=1;i+=2;continue
        if token=='}}':
            depth-=1
            if depth==0:parts.append(text[mark:i]);break
            i+=2;continue
        if token=='[[':links+=1;i+=2;continue
        if token==']]':links=max(0,links-1);i+=2;continue
        if text[i]=='|' and depth==1 and links==0:parts.append(text[mark:i]);mark=i+1
        i+=1
    result={}
    for part in parts[1:]:
        key,sep,value=part.partition('=')
        if sep:result[key.strip().lower().replace(' ','_')]=value.strip()
    return result


def country_text(raw):
    """Convert common flag/list markup to text without flattening unknowns."""
    import html
    text=re.sub(r'<!--.*?-->','',raw,flags=re.S)
    text=re.sub(r'<ref\b[^>]*>.*?</ref>|<ref\b[^>]*/>','',text,flags=re.I|re.S)
    text=re.sub(r'<br\s*/?>|</?li\b[^>]*>|</?div\b[^>]*>','\n',text,flags=re.I)
    text=re.sub(r'\[\[(?:File|Image):[^\]]*\]\]','',text,flags=re.I)
    text=re.sub(r'\[\[([^\]|]+)(?:\|([^\]]+))?\]\]',lambda m:m[2] or m[1],text)
    def expand(match):
        bits=[v.strip() for v in match[1].split('|')];kind=bits[0].lower().replace('_',' ')
        if kind in ('flag','flagu','flagcountry','flagicon','flagdeco'):
            if len(bits)<2:return match[0]
            return '' if kind in ('flagicon','flagdeco') else bits[1]
        if kind in ('plainlist','unbulleted list','ubl','ublist','hlist','flatlist'):
            return '\n'+'\n'.join(v for v in bits[1:] if not re.match(r'^\w+\s*=',v))+'\n'
        if kind in ('nowrap','nobr','small'):return '|'.join(bits[1:])
        if kind in ('circa','c.'):return 'circa '
        if kind in ('ndash','endash','snd','spaced ndash'):return '–'
        if len(bits)==1 and re.fullmatch('[A-Z]{3,4}',bits[0]):
            return {'ENG':'England','SCO':'Scotland','WLS':'Wales','USA':'United States','UKR':'Ukraine',
                    'URS':'Soviet Union','RUS':'Russia','YUG':'Yugoslavia','GER':'Germany','FRG':'West Germany',
                    'GDR':'East Germany','TCH':'Czechoslovakia','CZE':'Czech Republic','NED':'Netherlands',
                    'IND':'India','CHN':'China','POL':'Poland','HUN':'Hungary','FRA':'France','ESP':'Spain',
                    'USSR':'Soviet Union','BUL':'Bulgaria','BLR':'Belarus','ARM':'Armenia','LTU':'Lithuania',
                    'LAT':'Latvia','EST':'Estonia','ROU':'Romania','ROM':'Romania','BEL':'Belgium','SUI':'Switzerland',
                    'DEN':'Denmark','NOR':'Norway','SWE':'Sweden','FIN':'Finland','AUT':'Austria','CAN':'Canada',
                    'AUS':'Australia','ARG':'Argentina','CUB':'Cuba','BRA':'Brazil','ITA':'Italy'}.get(bits[0],match[0])
        return match[0]
    for _ in range(12):
        updated=re.sub(r'\{\{([^{}]*)\}\}',expand,text)
        if updated==text:break
        text=updated
    text=re.sub(r'<[^>]+>','',text)
    lines=[re.sub(r'^\s*\*\s*','',line).strip() for line in html.unescape(text).splitlines()]
    return '\n'.join(line for line in lines if line)


def title_candidates(name,aliases):
    result=[]
    for source in [name]+aliases:
        if re.search(r'[?\d/()]',source):continue
        source=re.sub(r'\s+(?:URS|GER|RUS|USA|ENG|Sr|Jr)\.?$','',source)
        family,sep,given=source.partition(',')
        value=(given.strip()+' '+family.strip()).strip() if sep else source.strip()
        if value not in result:result.append(value)
        if sep and given.strip() and len(given.strip().split()[0])>1:
            short=given.strip().split()[0]+' '+family.strip()
            if short not in result:result.append(short)
        if len(result)==2:break
        if len(result)>2:result=result[:2];break
    result += [title+' (chess player)' for title in list(result)]
    return result


def lead_life_dates(text):
    """Dates in the subject's introduction, not article/citation years."""
    text=re.sub(r'<ref\b[^>]*>.*?</ref>|<ref\b[^>]*/>|<!--.*?-->','',text,flags=re.I|re.S)
    lead=re.search(r"'''([^']+)'''(.{0,1200})",text,re.S)
    if not lead:return [],[]
    after=lead[2].split('\n\n')[0]
    plain=country_text(after)
    if not re.search(r'\bchess\s+(?:player|master|grandmaster|composer|problemist)\b',plain,re.I):return [],[]
    prefix=re.split(r'\b(?:was|is)\b',plain,maxsplit=1)[0]
    if not re.search(r'\([^)]*(?:1[6-9]|20)\d{2}',prefix):return [],[]
    values=list(dict.fromkeys(re.findall(r'\b(?:1[6-9]|20)\d{2}\b',prefix)))
    return (values[:1],values[1:2]) if len(values)<=2 else ([],[])


def biography_intro(text):
    text=re.sub(r'<ref\b[^>]*>.*?</ref>|<ref\b[^>]*/>|<!--.*?-->','',text,flags=re.I|re.S)
    lead=re.search(r"'''[^']+'''[^\n]*(?:\n(?!\n)[^\n]*)*",text)
    return country_text(lead[0]).replace("'''",'') if lead else ''


def has_chess_role(page):
    text=page.get('revisions',[{}])[0].get('slots',{}).get('main',{}).get('*','')
    infobox=re.search(r'\{\{\s*infobox([^|\n}]*)',text,re.I)
    lead=re.search(r"'''[^']+'''(.{0,1200})",text,re.S)
    lead_text=country_text(lead[1].split('\n\n')[0]) if lead else ''
    role=r'\bchess\s+(?:player|master|grandmaster|composer|problemist)\b'
    return bool((infobox and 'chess' in infobox[1].lower()) or re.search(role,lead_text,re.I))


def verified_page(page,target,aliases,known_qid,h):
    if 'missing' in page or 'disambiguation' in page.get('pageprops',{}):return False
    if known_qid and page.get('pageprops',{}).get('wikibase_item')==known_qid:return True
    text=page.get('revisions',[{}])[0].get('slots',{}).get('main',{}).get('*','')
    fields=template_fields(text)
    explicit_fide=(fields.get('fideid') or fields.get('fide_id') or '').strip()
    if explicit_fide and explicit_fide in target['fide_ids']:return True
    if not has_chess_role(page):return False
    names=[page.get('title','').split(' (')[0],country_text(fields.get('name',''))]
    if not any(compatible_name(alias,title,h) for alias in [target['name']]+aliases for title in names if title):return False
    birth_field=re.sub(r'<ref\b[^>]*>.*?</ref>|<ref\b[^>]*/>|<!--.*?-->','',fields.get('birth_date',''),flags=re.I|re.S)
    births=re.findall(r'\b(?:1[6-9]|20)\d{2}\b',birth_field)
    death_field=re.sub(r'<ref\b[^>]*>.*?</ref>|<ref\b[^>]*/>|<!--.*?-->','',fields.get('death_date',''),flags=re.I|re.S)
    deaths=re.findall(r'\b(?:1[6-9]|20)\d{2}\b',death_field)
    if not births:
        births,lead_deaths=lead_life_dates(text)
        if not deaths:deaths=lead_deaths
    if deaths and target['last_year']>int(deaths[0])+2:return False
    return len(set(births))==1 and 8<=target['first_year']-int(births[0])<=90 and target['last_year']-int(births[0])<=105


def page_profile(page,signature):
    revision=page['revisions'][0]
    fields=template_fields(revision['slots']['main']['*'])
    raw=fields.get('country') or fields.get('countries')
    return dict(signature=signature,title=page['title'],wikidata_id=page.get('pageprops',{}).get('wikibase_item'),
        match_basis='verified_wikipedia_biography',country_field=country_text(raw) if raw else None,
        raw_country_wikitext=raw,lead_text=biography_intro(revision['slots']['main']['*']),source='https://en.wikipedia.org/w/index.php?oldid='+str(revision['revid']))


def duration(seconds):
    if seconds is None:return 'estimating'
    seconds=max(0,seconds)
    if seconds<60:return f'{seconds:.1f}s'
    minutes,seconds=divmod(round(seconds),60)
    hours,minutes=divmod(minutes,60)
    return f'{hours}h {minutes:02d}m {seconds:02d}s' if hours else f'{minutes}m {seconds:02d}s'


def collect(targets,aliases,entities,previous,biographies,match_person,h,c,fetch,started=None,html_lead=None):
    started=time.monotonic() if started is None else started
    parsed={};cached_by_name={};raw_pages={}
    for file in h.CACHE.glob('*.json'):
        payload=h.read(file);response=payload.get('parse',{})
        if response.get('title') and 'text' in response:parsed[response['title']]=response
        for page in payload.get('query',{}).get('pages',{}).values():
            if page.get('revisions'):
                raw_pages[page['title']]=page
                for token in person_key(page.get('title','').split(' (')[0],h):cached_by_name.setdefault(token,{})[page['pageid']]=page
    store=h.BASE/'reference/yearly_countries/wikipedia_profiles.json'
    saved=h.read(store) if store.exists() else {}
    originally_unmatched={name for name,r in saved.items() if r.get('match_basis')=='wikipedia_profile_not_matched'}
    rejected_existing=[]
    results={};pending={}
    for name,target in targets.items():
        signature=hashlib.sha256(repr((name,target['fide_ids'],target['first_year'],target['last_year'])).encode()).hexdigest()
        prior=saved.get(name,{})
        if prior.get('match_basis')=='verified_wikipedia_biography' and prior.get('title') in raw_pages:
            # Earlier positive matches may have used an independently verified
            # identifier or alias. Recheck their chess role without discarding
            # that identity evidence over a nickname or transliteration.
            if not has_chess_role(raw_pages[prior['title']]):
                rejected_existing.append(dict(name=name,title=prior['title'],reason='Biography does not describe a chess player'))
                saved[name]=dict(signature=signature,country_field=None,match_basis='wikipedia_profile_not_matched',candidate_titles=title_candidates(name,aliases.get(name,[])))
        # Retry previous misses against the cached raw pages after parser fixes;
        # a stored rejection must not require a fresh network acquisition.
        if name in saved and saved[name].get('match_basis')=='wikipedia_profile_not_matched':
            possible={}
            for alias in [name]+aliases.get(name,[]):
                for token in person_key(alias,h):possible.update(cached_by_name.get(token,{}))
            valid=[page for page in possible.values() if verified_page(page,target,aliases.get(name,[]),None,h)]
            if len(valid)==1:saved[name]=page_profile(valid[0],signature)
        extra_titles=[]
        if name in saved and saved[name].get('match_basis')=='wikipedia_profile_not_matched':
            extra_titles=[title for title in title_candidates(name,aliases.get(name,[])) if title not in saved[name].get('candidate_titles',[])]
        if name in saved and saved[name].get('signature')==signature and not extra_titles:
            if saved[name].get('raw_country_wikitext'):
                saved[name]['country_field']=country_text(saved[name]['raw_country_wikitext'])
            title=saved[name].get('title')
            if title in raw_pages:saved[name]['lead_text']=biography_intro(raw_pages[title]['revisions'][0]['slots']['main']['*'])
            elif title in parsed and html_lead:saved[name]['lead_text']=html_lead(parsed[title]['text']['*'])
            results[name]=saved[name];continue
        old=biographies.get(name);item=entities.get(old.get('wikidata_id')) if old else None
        basis=old.get('match_basis') if item else None
        if not item:item,basis=match_person(target,aliases.get(name,[name]),entities,previous,False)
        qid=item.get('id') if item else None
        title=item.get('sitelinks',{}).get('enwiki',{}).get('title') if item else None
        # Reuse cached HTML directly even when its old request differs from
        # the new batch API. No new request for a completed biography.
        if title in parsed:
            response=parsed[title];parser=c.CountryCell();parser.feed(response['text']['*'])
            result=dict(signature=signature,title=title,wikidata_id=qid,match_basis=basis,
                country_field=parser.fields[0] if len(parser.fields)==1 else None,
                lead_text=html_lead(response['text']['*']) if html_lead else '',
                source='https://en.wikipedia.org/w/index.php?oldid='+str(response['revid']) if response.get('revid') else 'https://en.wikipedia.org/wiki/'+quote(title.replace(' ','_')))
            saved[name]=results[name]=result;continue
        choices=([title] if title else extra_titles or title_candidates(name,aliases.get(name,[])))
        pending[name]=dict(target=target,signature=signature,qid=qid,titles=choices,
            all_titles=list(dict.fromkeys(saved.get(name,{}).get('candidate_titles',[])+choices)))
    titles=sorted({title for row in pending.values() for title in row['titles']})
    batches=[titles[i:i+50] for i in range(0,len(titles),50)]
    urls=[('https://en.wikipedia.org/w/api.php?'+urlencode(dict(action='query',prop='revisions|pageprops',
        ppprop='wikibase_item|disambiguation',rvprop='ids|content',rvslots='main',redirects=1,format='json',titles='|'.join(batch)))) for batch in batches]
    downloads=sum(not (h.CACHE/(hashlib.sha256(url.encode()).hexdigest()+'.json')).exists() for url in urls)
    print(f'Wikipedia collection: {len(results)} reused profiles; {len(pending)} pending profiles; {downloads} uncached batch requests (up to 50 page titles each). No individual Wikidata searches.',flush=True)
    h.write(store,saved)
    print('Remaining-time estimates apply to the current phase; retry waits are included.',flush=True)
    pages=[];complete=True;download_seconds=0;download_count=0
    for index,url in enumerate(urls,1):
        batch_started=time.monotonic()
        reused=(h.CACHE/(hashlib.sha256(url.encode()).hexdigest()+'.json')).exists()
        if not reused and fetch:
            eta=download_seconds/download_count*(downloads-download_count) if download_count else None
            print(f'Wikipedia batch {index}/{len(urls)} starting | elapsed {duration(batch_started-started)} | download ETA {duration(eta)}',flush=True)
        try:payload=h.fetch_json(url,fetch)
        except FileNotFoundError:complete=False;continue
        pages.extend(payload.get('query',{}).get('pages',{}).values())
        took=time.monotonic()-batch_started
        if not reused:download_seconds+=took;download_count+=1
        remaining=max(0,downloads-download_count)
        eta=download_seconds/download_count*remaining if download_count else (0 if not remaining else None)
        print(f'Wikipedia batch {index}/{len(urls)} {"reused" if reused else "downloaded"} | this batch {duration(took)} | elapsed {duration(time.monotonic()-started)} | download ETA {duration(eta)}',flush=True)
    # Validate after all candidate pages are considered: a later batch might
    # contain a second plausible person. Raw responses are already resumable.
    if pages:
        by_qid={};by_name={}
        for page in pages:
            qid=page.get('pageprops',{}).get('wikibase_item')
            if qid:by_qid.setdefault(qid,[]).append(page)
            for token in person_key(page.get('title','').split(' (')[0],h):by_name.setdefault(token,[]).append(page)
        for name,row in pending.items():
            possible=by_qid.get(row['qid'],[]) if row['qid'] else []
            for alias in [name]+aliases.get(name,[]):
                for token in person_key(alias,h):possible=possible+by_name.get(token,[])
            candidates=[page for page in possible if verified_page(page,row['target'],aliases.get(name,[]),row['qid'],h)]
            unique={page['pageid']:page for page in candidates}
            if len(unique)!=1:continue
            results[name]=page_profile(next(iter(unique.values())),row['signature'])
        h.write(store,{**saved,**results})
    # Do not permanently cache absence when offline: the page may simply not
    # have been downloaded. Unmatched candidates are reported, never guessed.
    for name in pending:
        results.setdefault(name,dict(signature=pending[name]['signature'],country_field=None,
            match_basis='wikipedia_profile_not_matched',candidate_titles=pending[name]['all_titles']))
    if complete:h.write(store,{**saved,**results})
    unmatched=[dict(name=name,first_year=targets[name]['first_year'],last_year=targets[name]['last_year'],
        fide_ids=targets[name]['fide_ids'],candidate_titles=r.get('candidate_titles',[]))
        for name,r in results.items() if r.get('match_basis')=='wikipedia_profile_not_matched']
    h.write(store.with_name('unmatched_wikipedia_profiles.json'),unmatched)
    h.write(store.with_name('wikipedia_matching_summary.json'),dict(profiles=len(targets),unmatched=len(unmatched),
        recovered_from_previous_misses=sorted(name for name in originally_unmatched if results.get(name,{}).get('title')),
        rejected_existing=rejected_existing,uncached_batch_requests=downloads))
    return results
