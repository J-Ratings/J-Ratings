"""Fill missing website metadata for strong historical players from Wikidata.

No rating identities or calculation inputs are modified. Network acquisition is
explicit (--fetch), sequential, cached, and resumable. Ambiguous people/countries
remain blank. A representative flag is selected at the player's best pre-1971
year-start rating, not asserted as their country in every historical year.
"""
import argparse
import csv
import errno
from collections import defaultdict
import hashlib
import importlib.util
import json
from pathlib import Path
import re
import time
import unicodedata
import uuid
from email.utils import parsedate_to_datetime
from urllib.error import HTTPError, URLError
from urllib.parse import urlencode, quote, urlsplit
from urllib.request import Request, urlopen
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT/'Chess/pipeline_data'
OUT = BASE/'reference/historical_metadata'
CACHE = BASE/'cache/historical_metadata'
UA = 'J-RatingsHistoricalMetadata/1.0 (local chess history research; cached sequential requests)'
LAST_REQUEST = 0
REQUEST_INTERVAL = 5.0


class DownloadTooLarge(ValueError):
    pass


def retry_delay(header, attempt):
    try:
        return max(60 * 2**attempt, float(header))
    except (ValueError, TypeError):
        try:
            return max(60 * 2**attempt, parsedate_to_datetime(header).timestamp()-time.time())
        except (ValueError, TypeError, AttributeError):
            return 60 * 2**attempt


def request_bytes(url, accept, maximum=20_000_000):
    global LAST_REQUEST
    cooldown = CACHE/'request_cooldown.json'
    pacing_path = CACHE/'request_pacing.json'
    host = urlsplit(url).hostname or 'unknown'
    for attempt in range(4):
        pacing = read(pacing_path) if pacing_path.exists() else {}
        interval = max(REQUEST_INTERVAL, pacing.get(host, 0))
        not_before = read(cooldown).get('not_before', 0) if cooldown.exists() else 0
        delay = max(0, interval-(time.monotonic()-LAST_REQUEST), not_before-time.time())
        if delay > 10:
            print(f'Wikimedia cooldown: waiting {delay:.0f}s; cached downloads are safe.', flush=True)
        time.sleep(delay)
        LAST_REQUEST = time.monotonic()
        try:
            with urlopen(Request(url, headers={'User-Agent': UA, 'Accept': accept}), timeout=25) as response:
                data = response.read(maximum+1)
            if len(data)>maximum:
                raise DownloadTooLarge('Response exceeds download size limit')
            return data
        except HTTPError as error:
            if error.code not in (429, 502, 503, 504):
                raise
            delay = retry_delay(error.headers.get('Retry-After') if error.headers else None, attempt)
            reason = f'HTTP {error.code} from {host}'
            if error.code == 429:
                pacing[host] = min(60, max(15, interval*1.5))
                write(pacing_path,pacing)
                reason += f'; request spacing increased to {pacing[host]:.0f}s'
        except (URLError, TimeoutError) as error:
            delay = 60 * 2**attempt
            reason = f'{type(error).__name__} from {host}: {getattr(error,"reason",str(error))}'
        write(cooldown, dict(not_before=time.time()+delay))
        print(f'Request deferred ({reason}); retry after {delay:.0f}s (attempt {attempt+1}/4).', flush=True)
        if attempt == 3:
            raise RuntimeError('Wikimedia is still unavailable/rate-limiting. Cache and cooldown saved; rerun later to resume.')


def read(path):
    return json.loads(path.read_text(encoding='utf-8'))


def write(path, payload):
    write_text(path,json.dumps(payload, ensure_ascii=False, separators=(',', ':')))


def write_text(path, text):
    _atomic_write(path,text,False)


def write_bytes(path, data):
    _atomic_write(path,data,True)


def _atomic_write(path, payload, binary):
    path.parent.mkdir(parents=True, exist_ok=True)
    temporary = path.with_name(path.name+'.'+uuid.uuid4().hex+'.part')
    written=False
    # Windows readers/indexers can briefly deny atomic replacement. Keep the
    # previous complete file intact and retry; never fall back to truncation.
    for attempt in range(6):
        try:
            if not written:
                if binary:temporary.write_bytes(payload)
                else:temporary.write_text(payload,encoding='utf-8')
                written=True
            temporary.replace(path)
            return
        except OSError as error:
            transient=isinstance(error,PermissionError) or error.errno in (errno.EACCES,errno.EBUSY,errno.EINVAL) or getattr(error,'winerror',None) in (5,32,33)
            if attempt==5 or not transient:raise
            time.sleep(min(0.2*2**attempt,2))


def fetch_json(url, fetch):
    path = CACHE/(hashlib.sha256(url.encode()).hexdigest()+'.json')
    if path.exists():
        return read(path)
    if not fetch:
        raise FileNotFoundError('No cached Wikidata response. Run with --fetch first.')
    payload = json.loads(request_bytes(url, 'application/json'))
    if 'error' in payload:
        raise RuntimeError(str(payload['error']))
    write(path, payload)
    return payload


def api(parameters, fetch):
    return fetch_json('https://www.wikidata.org/w/api.php?'+urlencode(dict(format='json', **parameters)), fetch)


def entity(qid, fetch):
    payload = fetch_json('https://www.wikidata.org/wiki/Special:EntityData/'+qid+'.json', fetch)
    # EntityData may resolve redirects; retain the resolved entity ID as source.
    return payload['entities'].get(qid) or next(iter(payload['entities'].values()))


def value(statement):
    return statement.get('mainsnak', {}).get('datavalue', {}).get('value')


def claims(item, prop):
    return [row for row in item.get('claims', {}).get(prop, []) if row.get('rank') != 'deprecated' and value(row) is not None]


def year_of(value):
    hit = re.match(r'^\+?(\d{4,})-', value.get('time', '')) if isinstance(value, dict) else None
    return int(hit[1]) if hit else None


def years(item, prop):
    return [year for statement in claims(item, prop) if (year := year_of(value(statement))) is not None]


def key(name):
    text = unicodedata.normalize('NFKD', name).encode('ascii', 'ignore').decode().lower()
    return tuple(sorted(re.findall('[a-z]+', text)))


def compatible_name(canonical, candidate):
    # Use full source names; never shortened website display labels.
    if re.search(r'\d', canonical) or re.search(r'\d', candidate):
        return False
    def forms(name):
        name = re.sub(r'\s+(?:URS|USA|RUS|FRA|GER|ENG|Sr|Jr)\.?$', '', name)
        if ',' in name:
            family, given = name.split(',', 1)
            bits = re.findall('[a-z]+', unicodedata.normalize('NFKD', given).encode('ascii','ignore').decode().lower())
            return [(key(family), bits)] if bits else []
        words = re.findall('[a-z]+', unicodedata.normalize('NFKD', name).encode('ascii','ignore').decode().lower())
        return [(tuple(words[-1:]), words[:-1]), (tuple(words[:1]), words[1:])] if len(words)>1 else []
    if key(canonical) == key(candidate):
        return True
    for family, given in forms(canonical):
        for other_family, other_given in forms(candidate):
            if family != other_family or not given or not other_given:
                continue
            # Full first names must agree; optional middle initials can expand.
            if given[0] != other_given[0] or len(given[0]) < 2:
                continue
            if all(a == b or (len(a)==1 and b.startswith(a)) or (len(b)==1 and a.startswith(b))
                   for a,b in zip(given[1:],other_given[1:])):
                return True
    return False


def plausible_person(target, item, aliases):
    occupations = {value(row).get('id') for row in claims(item, 'P106') if isinstance(value(row), dict)}
    if 'Q10873124' not in occupations and not claims(item, 'P2962'):
        return False
    births, deaths = years(item, 'P569'), years(item, 'P570')
    if len(set(births)) != 1:
        return False
    birth = births[0]
    if not 8 <= target['first_year']-birth <= 90 or target['last_year']-birth > 105:
        return False
    if deaths and target['last_year'] > max(deaths)+2:
        return False
    labels = [x['value'] for x in item.get('labels', {}).values()]
    labels += [x['value'] for values in item.get('aliases', {}).values() for x in values]
    return any(compatible_name(source, name) for source in aliases for name in labels)


def select_at_year(statements, year):
    """Never choose arbitrarily among several countries or flag designs."""
    dated, undated = [], []
    for statement in statements:
        qualifiers = statement.get('qualifiers', {})
        starts = [year_of(x.get('datavalue', {}).get('value')) for x in qualifiers.get('P580', [])]
        ends = [year_of(x.get('datavalue', {}).get('value')) for x in qualifiers.get('P582', [])]
        starts, ends = [x for x in starts if x is not None], [x for x in ends if x is not None]
        if starts or ends:
            if (not starts or max(starts)<=year) and (not ends or min(ends)>=year):
                dated.append(value(statement))
        else:
            undated.append(value(statement))
    chosen = dated if dated else undated
    unique = {json.dumps(x, sort_keys=True): x for x in chosen}
    return next(iter(unique.values())) if len(unique)==1 else None


def select_country(item, year):
    sport = claims(item, 'P1532')
    citizenship = select_at_year(claims(item, 'P27'), year)
    # An undated Russia claim must not compete with a recorded USSR sporting
    # claim before the Russian federation existed. Apply this only to the
    # explicit predecessor/successor pair, not to names or places of birth.
    # Source: https://www.ruchess.ru/en/federation/ (founded 15 February 1992).
    if 1923 <= year <= 1991 and any(value(row).get('id') == 'Q15180' for row in sport):
        sport = [row for row in sport if not (value(row).get('id') == 'Q159'
                 and not any(row.get('qualifiers', {}).get(prop) for prop in ('P580','P582')))]
    # Dated citizenship can disambiguate countries already recorded for sport.
    # End-only qualifiers on a later sporting country do not override this.
    if citizenship and any(value(row).get('id') == citizenship.get('id') for row in sport):
        return citizenship, 'country_for_sport_supported_by_citizenship'
    selected = select_at_year(sport or claims(item, 'P27'), year)
    # A unique sporting-country value is not reliable merely because it is
    # unique. Contradictory contemporaneous citizenship requires review.
    if sport and selected and citizenship and selected.get('id') != citizenship.get('id'):
        return None, 'held_conflicting_sport_and_citizenship'
    return selected, 'country_for_sport' if sport else 'citizenship'


def repair_cached_country_conflicts():
    path = OUT/'matched_players.json'
    if not path.exists():
        return
    results = read(path)
    entities = {}
    for file in CACHE.glob('*.json'):
        entities.update(read(file).get('entities', {}))
    changed = 0
    for row in results.values():
        if row.get('country_basis') in ('wikipedia_chess_infobox','biography_nationality'):
            continue
        item = entities.get(row.get('wikidata_id'))
        if not item:
            continue
        _, basis = select_country(item, row['representative_year'])
        if basis == 'held_conflicting_sport_and_citizenship' and (row.get('flag') or row.get('country_label')):
            row.update(flag='', country_label='', country_id='', country_basis=basis)
            changed += 1
    if changed:
        backup = OUT/'matched_players.before_country_guard.json'
        if not backup.exists():
            write(backup, read(path))
        write(path, results)
        print(f'Held {changed} cached country assignments with contradictory evidence; gender retained.', flush=True)


def collection_queries(name):
    path = BASE/'reference/consolidated_identity_draft/collection_profiles.csv'
    if not path.exists():
        return []
    queries = set()
    with path.open(encoding='utf-8-sig', newline='') as stream:
        for row in csv.DictReader(stream):
            if row['canonical_name'] == name and compatible_name(name, row['subject']):
                family, _, given = row['subject'].partition(',')
                queries.add((given.strip()+' '+family.strip()).strip())
    return sorted(queries)


def targets(top_per_year=0):
    players = read(ROOT/'Chess/data/classical/players.json')
    eras = read(ROOT/'Chess/data/classical/era_starts.json')
    first, best, peak, decades = {}, {}, {}, defaultdict(dict)
    annual=defaultdict(dict)
    for row in eras:
        ident, year = row['id'], int(row['era'])
        first[ident] = min(first.get(ident, year), year)
        if year >= 1971:
            continue
        annual[year][ident]=max(annual[year].get(ident,-1),row['elo'])
        if row['elo'] > best.get(ident, -1):
            best[ident], peak[ident] = row['elo'], year
        decade = year//10*10
        decades[decade][ident] = max(decades[decade].get(ident, -1), row['elo'])
    missing = {row['id']: row for row in players if row['id'] in best and (not row.get('flag') or not row.get('gender'))}
    if top_per_year:
        selected=set()
        for scores in annual.values():
            selected.update(sorted(scores,key=lambda ident:(-scores[ident],ident))[:top_per_year])
        selected.intersection_update(missing)
    else:
        selected = set(sorted(missing, key=lambda ident:-best[ident])[:75])
        for scores in decades.values():
            selected.update(sorted((ident for ident in scores if ident in missing), key=lambda ident:-scores[ident])[:3])
    return [dict(name=missing[ident]['name'], id=ident, first_year=first[ident],
                 last_year=int(missing[ident]['last_game'][:4]), peak_year=peak[ident], strength=best[ident])
            for ident in sorted(selected, key=lambda ident:-best[ident])]


def expand_targets(top_per_year=10):
    if top_per_year<1:raise ValueError('Historical top-per-year selection must be positive')
    path=OUT/'targets.json'
    previous=read(path) if path.exists() else []
    combined={row['name']:row for row in previous}
    fresh=targets(top_per_year)
    added=sum(row['name'] not in combined for row in fresh)
    combined.update({row['name']:row for row in fresh})
    selected=sorted(combined.values(),key=lambda row:(-row['strength'],row['name']))
    write(path,selected)
    summary=dict(top_per_year=top_per_year,before_year=1971,new_profiles_selected=added,
                 total_profiles_selected=len(selected),rating_calculation_required=False,
                 selection='Every player ranked in the top N of any exported historical year; previous targets preserved')
    write(OUT/'selection_summary.json',summary)
    print(json.dumps(summary,indent=2))


def ensure_flag(country, year, fetch):
    iso = [value(row) for row in claims(country, 'P297')]
    if not claims(country, 'P576') and len(set(iso)) == 1 and re.fullmatch('[A-Za-z]{2}', iso[0]):
        code = iso[0].lower()
        if (ROOT/'flags'/(code+'.svg')).exists():
            return code
    code = 'wd-'+country['id'].lower()
    path = ROOT/'flags'/(code+'.svg')
    # The site uses one representative flag, not a flag-design timeline. An
    # already sourced country flag remains usable when several designs overlap.
    if path.exists():
        return code
    filename = select_at_year(claims(country, 'P41'), year)
    if not isinstance(filename, str) or not filename.lower().endswith('.svg'):
        return ''
    if not fetch:
        return ''
    url = 'https://commons.wikimedia.org/wiki/Special:FilePath/'+quote(filename.replace(' ', '_'))
    data = request_bytes(url, 'image/svg+xml', 2_000_000)
    if len(data)>2_000_000:
        raise ValueError('Flag SVG exceeds size limit')
    image = ET.fromstring(data)
    if image.tag.split('}')[-1] != 'svg':
        raise ValueError('Flag response is not SVG')
    # Keep image geometry and internal references; remove executable content.
    for parent in image.iter():
        for child in list(parent):
            if child.tag.split('}')[-1].lower() in ('script', 'foreignobject', 'image'):
                parent.remove(child)
        for attribute in list(parent.attrib):
            if attribute.lower().startswith('on') or (attribute.split('}')[-1] == 'href' and not parent.attrib[attribute].startswith('#')):
                del parent.attrib[attribute]
    ET.register_namespace('', 'http://www.w3.org/2000/svg')
    write_bytes(path,ET.tostring(image, encoding='utf-8', xml_declaration=True))
    return code


def refresh_cached_countries():
    path = OUT/'matched_players.json'
    if not path.exists():
        return
    results = read(path)
    entities = {}
    for file in CACHE.glob('*.json'):
        entities.update(read(file).get('entities', {}))
    filled = 0
    for row in results.values():
        if row.get('country_basis') in ('wikipedia_chess_infobox','biography_nationality'):
            continue
        item = entities.get(row.get('wikidata_id'))
        if not item:
            continue
        selected, basis = select_country(item, row['representative_year'])
        if not selected or selected.get('id') not in entities:
            continue
        country = entities[selected['id']]
        flag = ensure_flag(country, row['representative_year'], False)
        if not flag:
            continue
        filled += not bool(row.get('flag'))
        row.update(flag=flag,country_id=country['id'],country_label=country.get('labels',{}).get('en',{}).get('value',''),country_basis=basis)
    write(path,results)
    print(f'Resolved {filled} additional historical flags using cached evidence only.',flush=True)


def acquire(fetch):
    repair_cached_country_conflicts()
    policy = read(BASE/'reference/identity_resolution/active_policy.json')
    aliases = defaultdict(list)
    for row in policy['identities']:
        aliases[row['canonical_name']].append(row['name'])
    chosen = read(OUT/'targets.json') if (OUT/'targets.json').exists() else targets()
    OUT.mkdir(parents=True, exist_ok=True)
    write(OUT/'targets.json', chosen)
    results = read(OUT/'matched_players.json') if (OUT/'matched_players.json').exists() else {}
    decisions = []
    country_names = {}
    print(f'{len(chosen)} strong historical profiles selected. Cached, sequential Wikidata requests.', flush=True)
    print(f'{sum(row["name"] in results for row in chosen)} existing matched biographies will be reused without searching again.',flush=True)
    for index, target in enumerate(chosen, 1):
        name = target['name']
        if name in results:
            decisions.append(dict(name=name,status='matched',reused=True,wikidata_id=results[name]['wikidata_id']))
            continue
        family, _, given = name.partition(',')
        query = (given.strip().split()[0]+' '+family) if given.strip() else name
        unique = {}
        for search_query in dict.fromkeys([query]+collection_queries(name)):
            search = api(dict(action='wbsearchentities', search=search_query, language='en', limit=8), fetch)
            hits = search.get('search', [])
            batch = api(dict(action='wbgetentities', ids='|'.join(hit['id'] for hit in hits),
                             props='labels|aliases|claims', languages='en|de|fr|es|ru', redirects='yes'), fetch) if hits else {'entities': {}}
            for item in batch.get('entities', {}).values():
                if plausible_person(target, item, aliases[name]):
                    unique[item['id']] = item
            if unique:
                break
        if len(unique) != 1:
            decisions.append(dict(name=name, status='ambiguous_or_unmatched', candidates=list(unique)))
            print(f'[{index}/{len(chosen)}] Held: {name}', flush=True)
            continue
        item = next(iter(unique.values()))
        source = 'https://www.wikidata.org/wiki/'+item['id']
        genders = {value(row).get('id') for row in claims(item, 'P21') if isinstance(value(row), dict)}
        gender = {'Q6581097': 'male', 'Q6581072': 'female'}.get(next(iter(genders)), '') if len(genders)==1 else ''
        country, basis = select_country(item, target['peak_year'])
        row = dict(name=name, wikidata_id=item['id'], source=source, gender=gender,
                   flag='', country_label='', country_id='', country_basis=basis,
                   representative_year=target['peak_year'])
        if isinstance(country, dict) and country.get('id'):
            country_item = entity(country['id'], fetch)
            row['country_id'] = country_item['id']
            row['country_label'] = country_item.get('labels', {}).get('en', {}).get('value', '')
            row['flag'] = ensure_flag(country_item, target['peak_year'], fetch)
            if row['flag']:
                country_names[row['flag']] = row['country_label']
        previous = results.get(name,{})
        if previous.get('wikidata_id')==row['wikidata_id'] and previous.get('country_basis') in ('wikipedia_chess_infobox','biography_nationality'):
            for field in ('flag','country_id','country_label','country_basis','country_source'):
                row[field]=previous.get(field,'')
        results[name] = row
        decisions.append(dict(name=name, status='matched', **{key: row[key] for key in ('wikidata_id', 'gender', 'country_label', 'flag')}))
        write(OUT/'matched_players.json', results)
        write(OUT/'decisions.json', decisions)
        print(f'[{index}/{len(chosen)}] {name}: {gender or "gender held"}; {row["country_label"] or "country held"}', flush=True)
    write(OUT/'decisions.json', decisions)
    return results


def historical_uk(row):
    label=' '.join(str(row.get('country_label','')).lower().split())
    return row.get('flag') in ('gb','gb-eng','gb-sct','gb-wls','gb-nir') or label in {
        'uk','united kingdom','great britain','great britain and northern ireland',
        'united kingdom of great britain and northern ireland',
        'united kingdom of great britain and ireland','kingdom of great britain',
        'england','scotland','wales','northern ireland'}


def enrich():
    repair_cached_country_conflicts()
    refresh_cached_countries()
    path = OUT/'matched_players.json'
    if not path.exists():
        print('No historical metadata cache yet; existing export unchanged.')
        return
    metadata = read(path)
    for row in metadata.values():
        if historical_uk(row):
            row.setdefault('original_country_label',row.get('country_label',''))
            row.update(flag='gb',country_label='UK',country_display_standard='historical_uk')
    # A validated registry merge may choose an alias which previously had no
    # biography metadata. Carry unambiguous source fields to that canonical
    # name; never pick arbitrarily between different recorded countries.
    policy_path=ROOT/'Chess/pipeline_data/reference/identity_resolution/active_policy.json'
    if policy_path.exists():
        identities=read(policy_path)['identities']
        destinations={row['name']:row['canonical_name'] for row in identities}
        normalised=defaultdict(set)
        for name,destination in destinations.items():normalised[' '.join(name.split())].add(destination)
        grouped=defaultdict(list)
        for name,row in list(metadata.items()):
            choices=normalised.get(' '.join(name.split()),set())
            destination=destinations.get(name) or (next(iter(choices)) if len(choices)==1 else None)
            if destination:grouped[destination].append(row)
        for name,rows in grouped.items():
            base=dict(metadata.get(name,rows[0]));base['name']=name
            genders={row['gender'] for row in rows if row.get('gender')}
            if not base.get('gender') and len(genders)==1:base['gender']=next(iter(genders))
            flags={row['flag'] for row in rows if row.get('flag')}
            if name not in metadata and len(flags)>1:
                base.update(flag='',country_label='',country_id='',country_basis='held_merged_country_conflict')
                base.pop('country_source',None)
            if name not in metadata and len(genders)>1:base['gender']=''
            if not base.get('flag') and len(flags)==1:
                known=next(row for row in rows if row.get('flag'))
                for field in ('flag','country_label','country_id','country_basis','country_source','representative_year','documented_nationality'):
                    if field in known:base[field]=known[field]
            metadata[name]=base
    for row in metadata.values():
        if historical_uk(row):
            row.setdefault('original_country_label',row.get('country_label',''))
            row.update(flag='gb',country_label='UK',country_display_standard='historical_uk')
    write(path,metadata)
    countries = {row['flag']: row['country_label'] for row in metadata.values() if row.get('flag') and row.get('country_label')}
    write_text(ROOT/'Chess/historical-countries.js','/* Generated historical country labels. */\nwindow.ChessHistoricalCountries = '+json.dumps(countries, ensure_ascii=False)+';\n')
    for pool in ('classical', 'rapid', 'blitz', 'freestyle'):
        folder = ROOT/'Chess/data'/pool
        files = [folder/'players.json', folder/'era_starts.json'] + list((folder/'snapshots').glob('*.json'))
        flags, genders = 0, 0
        for file in files:
            if not file.exists():
                continue
            payload = read(file)
            rows = payload if isinstance(payload, list) else payload.get('players', [])
            changed = False
            for player in rows:
                if not isinstance(player, dict) or 'name' not in player:
                    continue
                row = metadata.get(player.get('name'))
                if not row:
                    continue
                fide_home_nation=bool(player.get('fide_id')) and player.get('federation') in ('ENG','SCO','WLS','NIR')
                if player.get('historical_country_source') and not fide_home_nation and historical_uk(dict(flag=player.get('flag'),country_label=player.get('historical_country_label'))):
                    player.update(flag='gb',historical_country_label='UK')
                    changed=True
                if player.get('historical_country_source') and player.get('flag') and player['flag'] != row.get('flag'):
                    for field in ('historical_country_label','historical_country_source','historical_country_year','historical_country_basis'):
                        player.pop(field,None)
                    changed = True
                if not player.get('gender') and row.get('gender'):
                    player.update(gender=row['gender'], historical_gender_source=row['source'])
                    genders += file.name == 'players.json'
                    changed = True
                if not player.get('flag') and row.get('flag') and (ROOT/'flags'/(row['flag']+'.svg')).exists():
                    player.update(flag=row['flag'], historical_country_label=row['country_label'],
                                  historical_country_source=row.get('country_source',row['source']), historical_country_year=row['representative_year'],
                                  historical_country_basis=row['country_basis'])
                    flags += file.name == 'players.json'
                    changed = True
            if changed:
                write(file, payload)
        meta_path = folder/'meta.json'
        if meta_path.exists():
            meta = read(meta_path)
            meta['historical_metadata_source'] = 'https://www.wikidata.org/'
            meta['flag_basis'] = 'Latest FIDE federation where available; historical gaps use sourced representative sporting country, citizenship, or explicitly documented general nationality (not a dated federation)'
            write(meta_path,meta)
        print(f'{pool}: filled {flags} player flags and {genders} player gender fields.', flush=True)


if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('--fetch', action='store_true')
    parser.add_argument('--plan', action='store_true')
    parser.add_argument('--repair-cache', action='store_true')
    parser.add_argument('--expand',action='store_true')
    parser.add_argument('--top-per-year',type=int,default=10)
    arguments = parser.parse_args()
    if arguments.expand:
        expand_targets(arguments.top_per_year)
    if arguments.repair_cache:
        repair_cached_country_conflicts()
    elif arguments.plan:
        chosen = read(OUT/'targets.json') if arguments.expand else targets()
        if not arguments.expand:write(OUT/'targets.json', chosen)
        print(f'{len(chosen)} strong historical players selected; no requests or website changes.')
    else:
        if arguments.fetch:
            acquire(True)
        enrich()
