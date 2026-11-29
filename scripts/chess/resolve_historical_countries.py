"""General country fallback from matched players' chess infoboxes.

No player-specific exceptions. Wikidata sitelinks identify biographies; only
their explicit Country field and any associated years establish representation.
"""
import argparse
from collections import defaultdict
from html.parser import HTMLParser
import importlib.util
import json
from pathlib import Path
import re
from urllib.parse import urlencode, quote

spec = importlib.util.spec_from_file_location('historical',Path(__file__).with_name('historical_player_metadata.py'))
h = importlib.util.module_from_spec(spec)
spec.loader.exec_module(h)
OUT = h.OUT/'country_fallback'


def get_entities(ids,fetch,**parameters):
    """Reuse old batches; split an oversized response rather than retry it."""
    result={}
    def batch(values):
        try:
            response=h.api(dict(action='wbgetentities',ids='|'.join(values),**parameters),fetch)
            result.update(response['entities'])
        except h.DownloadTooLarge:
            if len(values)==1:
                raise h.DownloadTooLarge('Single entity exceeds the response limit: '+values[0])
            middle=len(values)//2
            print(f'Splitting oversized entity batch: {len(values)} -> {middle} + {len(values)-middle}',flush=True)
            batch(values[:middle]);batch(values[middle:])
    for start in range(0,len(ids),40):batch(ids[start:start+40])
    return result


def flag_properties(country,fetch):
    if 'claims' in country:return country
    country=dict(country,claims={})
    # Only three country properties are needed. Entire country records can
    # contain megabytes of unrelated population, economic and geography claims.
    for prop in ('P297','P576','P41'):
        response=h.api(dict(action='wbgetclaims',entity=country['id'],property=prop),fetch)
        country['claims'].update(response.get('claims',{}))
    return country


class CountryCell(HTMLParser):
    def __init__(self):
        super().__init__()
        self.depth=0;self.cell='';self.heading=[];self.content=[];self.fields=[]
        self.suppressed=0

    def handle_starttag(self,tag,attrs):
        if tag in ('style','script'):
            self.suppressed+=1
            return
        attrs=dict(attrs)
        if tag=='table':
            if self.depth:self.depth+=1
            elif 'infobox' in attrs.get('class','').split():self.depth=1
        if self.depth!=1:return
        if tag=='tr':self.heading=[];self.content=[];self.cell=''
        if tag in ('th','td'):self.cell=tag
        if tag in ('br','li','div') and self.cell=='td':self.content.append('\n')

    def handle_endtag(self,tag):
        if tag in ('style','script') and self.suppressed:
            self.suppressed-=1
            return
        if self.depth==1:
            if tag=='tr':
                heading=' '.join(''.join(self.heading).split()).lower()
                if heading in ('country','countries'):self.fields.append(''.join(self.content))
                self.cell=''
            elif tag in ('th','td'):self.cell=''
        if tag=='table' and self.depth:self.depth-=1

    def handle_data(self,data):
        if self.suppressed:return
        if self.depth==1:
            if self.cell=='th':self.heading.append(data)
            elif self.cell=='td':self.content.append(data)


def period(text):
    text=text.lower().replace('\u2013','-').replace('\u2014','-').replace('\u2212','-')
    span=re.search(r'\b(1[6-9]\d{2}|20\d{2})\s*-\s*(1[6-9]\d{2}|20\d{2})\b',text)
    if span:return int(span[1]),int(span[2])
    ongoing=re.search(r'\b(1[6-9]\d{2}|20\d{2})\s*-\s*(?:present|current)\b',text)
    if ongoing:return int(ongoing[1]),9999
    bounded=re.search(r'\b(until|before|through|since|from|after)\s+(1[6-9]\d{2}|20\d{2})\b',text)
    if bounded:
        kind,year=bounded[1],int(bounded[2])
        if kind in ('until','through','before'):return 0,year-(kind=='before')
        return year+(kind=='after'),9999
    return None


def choose_country(text,countries,year):
    # Infobox list entries describe separate periods. An unknown country in
    # one period must not invalidate a clear, non-overlapping later period.
    lines=[line.strip() for line in text.splitlines() if line.strip()]
    if len(lines)>1:
        active=[]
        for line in lines:
            bounds=period(line)
            if bounds and bounds[0]<=year<=bounds[1]:active.append(line)
        if active:
            answers=[_choose_country(line,countries,year) for line in active]
            if any(not qid for qid,_ in answers):return None,'unresolved_active_country_period'
            unique={qid for qid,_ in answers}
            return (next(iter(unique)),'explicit_country_period') if len(unique)==1 else (None,'overlapping_country_periods')
    return _choose_country(text,countries,year)


def _choose_country(text,countries,year):
    """Resolve explicit date ranges; do not infer nationality from biography."""
    options=[];priority={}
    for qid,item in countries.items():
        names={item.get('labels',{}).get('en',{}).get('value','')}
        names.update(row['value'] for row in item.get('aliases',{}).get('en',[]))
        for name in names:
            if len(name)<3:continue
            for hit in re.finditer(r'(?<!\w)'+re.escape(name)+r'(?!\w)',text,re.I):
                option=(hit.start(),hit.end(),qid)
                options.append(option)
                priority[option]=0 if name==item.get('labels',{}).get('en',{}).get('value','') else 1
    # Prefer longer full country names to overlapping shorter aliases.
    options.sort(key=lambda row:(-(row[1]-row[0]),priority[row],row[0],row[2]))
    selected=[]
    for candidate in options:
        overlaps=[row for row in selected if candidate[0]<row[1] and row[0]<candidate[1]]
        if overlaps:
            if any(row[:2]==candidate[:2] and row[2]!=candidate[2] and priority[row]==priority[candidate] for row in overlaps):
                return None,'ambiguous_country_label'
            continue
        selected.append(candidate)
    selected.sort()
    if not selected:return None,'no_recognised_country'
    residue=text
    for start,end,_ in reversed(selected):residue=residue[:start]+' '+residue[end:]
    residue=re.sub(r'\[[^\]]*\]','',residue)
    residue=re.sub(r'\b(until|before|through|since|from|after|to|and|present)\b','',residue,flags=re.I)
    if re.search('[A-Za-z]',residue):return None,'unrecognised_country_text'
    dated=[]
    for index,(start,end,qid) in enumerate(selected):
        tail=text[end:selected[index+1][0] if index+1<len(selected) else len(text)]
        bounds=period(tail)
        if not bounds and re.search(r'\b(?:1[6-9]|20)\d{2}\b',tail):
            return None,'unparsed_country_period'
        if bounds and bounds[0]<=year<=bounds[1]:dated.append(qid)
    unique=set(dated)
    if len(unique)==1:return next(iter(unique)),'explicit_country_period'
    if len(unique)>1:return None,'overlapping_country_periods'
    if len({row[2] for row in selected})==1 and all(period(text[row[1]:]) is None for row in selected):
        return selected[0][2],'single_country_infobox'
    return None,'multiple_countries_without_matching_period'


def main(fetch):
    path=h.OUT/'matched_players.json'
    metadata=h.read(path)
    pending=[row for row in metadata.values() if not row.get('flag')]
    print(f'Checking all {len(pending)} matched historical profiles still missing flags. No player-specific overrides.',flush=True)
    if not pending:return
    ids=sorted({row['wikidata_id'] for row in pending})
    cached={}
    for file in h.CACHE.glob('*.json'):
        for qid,item in h.read(file).get('entities',{}).items():cached.setdefault(qid,{}).update(item)
    biographies={qid:cached[qid] for qid in ids if qid in cached and 'sitelinks' in cached[qid] and 'claims' in cached[qid]}
    missing=[qid for qid in ids if qid not in biographies]
    biographies.update(get_entities(missing,fetch,props='sitelinks|claims',sitefilter='enwiki'))
    country_ids=set()
    for item in biographies.values():
        for prop in ('P1532','P27'):
            country_ids.update(h.value(row)['id'] for row in h.claims(item,prop) if isinstance(h.value(row),dict) and h.value(row).get('id'))
    ids=sorted(country_ids)
    countries={qid:cached[qid] for qid in ids if qid in cached and cached[qid].get('labels',{}).get('en')}
    missing=[qid for qid in ids if qid not in countries]
    if fetch:countries.update(get_entities(missing,fetch,props='labels|aliases',languages='en'))
    # Infoboxes are an independent representation source; a country need not
    # already be on that person's incomplete Wikidata record. Expand the shared
    # country vocabulary using countries recorded across the cached biographies.
    for person in cached.values():
        for prop in ('P1532','P27'):
            for claim in h.claims(person,prop):
                country_id=h.value(claim).get('id')
                if country_id in cached and cached[country_id].get('labels',{}).get('en'):
                    countries.setdefault(country_id,cached[country_id])
    # Reuse full country evidence already obtained by the first metadata pass.
    for file in h.CACHE.glob('*.json'):
        for qid,item in h.read(file).get('entities',{}).items():
            if qid in countries and 'claims' in item:countries[qid]['claims']=item['claims']
    reports=[]
    for index,row in enumerate(pending,1):
        item=biographies[row['wikidata_id']]
        title=item.get('sitelinks',{}).get('enwiki',{}).get('title')
        report=dict(name=row['name'],status='held_no_english_biography')
        if title:
            url='https://en.wikipedia.org/w/api.php?'+urlencode(dict(action='parse',page=title,prop='text',section=0,format='json'))
            response=h.fetch_json(url,fetch)['parse']
            parser=CountryCell();parser.feed(response['text']['*'])
            candidates=dict(countries)
            if len(parser.fields)==1:
                qid,status=choose_country(parser.fields[0],candidates,row['representative_year'])
                report.update(status=status,country_field=parser.fields[0],representative_year=row['representative_year'])
                if qid:
                    try:
                        candidates[qid]=flag_properties(candidates[qid],fetch)
                        flag=h.ensure_flag(candidates[qid],row['representative_year'],fetch)
                    except FileNotFoundError:
                        report['status']='held_flag_metadata_not_cached'
                        flag=''
                    if flag:
                        source=('https://en.wikipedia.org/w/index.php?oldid='+str(response['revid']) if response.get('revid')
                                else 'https://en.wikipedia.org/wiki/'+quote(title.replace(' ','_')))
                        row.update(flag=flag,country_id=qid,country_label=candidates[qid]['labels']['en']['value'],
                                   country_basis='wikipedia_chess_infobox',country_source=source)
                        report.update(status='resolved',country_id=qid,source=source)
            else:report['status']='held_no_unique_country_field'
        reports.append(report)
        h.write(path,metadata)
        h.write(OUT/'decisions.json',reports)
        print(f'[{index}/{len(pending)}] {row["name"]}: {report["status"]}',flush=True)
    h.enrich()
    print(json.dumps(dict(profiles_checked=len(reports),new_flags=sum(row['status']=='resolved' for row in reports),ratings_changed=False)))


if __name__=='__main__':
    parser=argparse.ArgumentParser();parser.add_argument('--fetch',action='store_true')
    main(parser.parse_args().fetch)
