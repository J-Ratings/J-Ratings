"""Classify saved source evidence and audit ALL old fuzzy aliases. Read-only."""
import csv
from collections import Counter, defaultdict
from datetime import datetime
import importlib.util
import json
from pathlib import Path
import re
import sqlite3

ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT / 'Chess/pipeline_data'
WORK = BASE / 'rebuilds/full_two_pass_identities_v1'
OUT = WORK / 'source_analysis'


def read(path):
    with path.open(encoding='utf-8-sig', newline='') as f:
        yield from csv.DictReader(f)


def write(path, rows, fields):
    with path.open('w', encoding='utf-8-sig', newline='') as f:
        w = csv.DictWriter(f, fieldnames=fields)
        w.writeheader(); w.writerows(rows)


def normalise(name):
    name = ' '.join(name.replace('\u00a0', ' ').split())
    name = re.sub(r'\s*,\s*', ', ', name)
    name = re.sub(r'\s*\.\s*', '.', name)
    name = re.sub(r"\s*'\s*", "'", name)
    return re.sub(r'[.,;:]+$', '', name)


def date_value(raw):
    if not re.match(r'^\d{4}\.', raw):
        return ''
    if '?' in raw or re.match(r'^\d{4}\.(00\.\d{2}|\d{2}\.00)$', raw):
        return raw[:4] + '-07-01'
    try:
        return datetime.strptime(raw, '%Y.%m.%d').strftime('%Y-%m-%d')
    except ValueError:
        return ''


def classify_duplicates(records, expected):
    if len(records) != expected:
        return 'source_count_mismatch'
    if any(not r['Round'] or not r['mainline_sha256'] for r in records):
        return 'insufficient_round_or_moves'
    profiles = {(r['Round'], r['Variant'], r['FEN'], r['mainline_sha256']) for r in records}
    if len(profiles) == 1:
        return 'same_round_setup_and_moves'
    if len({r['Round'] for r in records}) == len(records):
        return 'different_rounds'
    return 'mixed_or_conflicting_rounds_and_moves'


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    aliases = {r['raw']: r['canonical'] for r in read(BASE / 'cache/alias_map_cache.csv')}
    manual = {r['alias']: r['canonical'] for r in read(OUT / 'manual_aliases.csv')}
    policy = json.loads((WORK / 'identity_policy.json').read_text(encoding='utf-8'))
    accepted = {r['name']: r['canonical_name'] for r in policy['identities']}
    cache = {}

    def canonical(raw):
        if raw not in cache:
            name = normalise(raw)
            name = manual.get(name, name)
            base = re.sub(r'\s+\((?:wh|bl)\)$', '', name, flags=re.I)
            if base in aliases:
                name = base
            name = aliases.get(name, name)
            cache[raw] = accepted.get(name, name)
        return cache[raw]

    self_targets = list(read(WORK / 'validation/self_opponents.csv'))
    duplicate_targets = list(read(WORK / 'validation/introduced_duplicate_candidates.csv'))
    keys = set()
    for r in self_targets:
        keys.add((r['SourceFile'], r['Date'], r['Event'], r['White'], r['Black'], r['Result']))
    for r in duplicate_targets:
        for source in r['sources'].split('; '):
            keys.add((source, r['Date'], r['Event'], r['White'], r['Black'], r['Result']))
    index = defaultdict(list)
    print('Matching saved raw records to validation targets...', flush=True)
    for path in sorted((WORK / 'source_audit').glob('*.csv')):
        for r in read(path):
            key = (r['source_file'], date_value(r['Date'] or r['UTCDate']), r['Event'],
                   canonical(r['White']), canonical(r['Black']), r['Result'])
            if key in keys:
                index[key].append(r)
    self_rows = []; raw_self_rows = []
    for r in self_targets:
        key = (r['SourceFile'], r['Date'], r['Event'], r['White'], r['Black'], r['Result'])
        records = index[key]
        if not records:
            status = 'unmatched_source_record'
        elif all(x['White'] == x['Black'] for x in records):
            status = 'literal_self_in_source'
        elif all(x['White'] != x['Black'] for x in records):
            status = 'legacy_name_merge_collision'
        else:
            status = 'mixed_source_evidence'
        self_rows.append(dict(source=r['SourceFile'], date=r['Date'], event=r['Event'],
            name=r['White'], status=status, matching_source_records=len(records)))
        for x in records:
            raw_self_rows.append({k:x[k] for k in ['source_file','source_game_number','Date','UTCDate','Event','Round','White','Black','WhiteFideId','BlackFideId','Result']})
    duplicate_rows = []
    for r in duplicate_targets:
        records = []
        for source in r['sources'].split('; '):
            records.extend(index[(source,r['Date'],r['Event'],r['White'],r['Black'],r['Result'])])
        duplicate_rows.append(dict(category=r['Category'],date=r['Date'],event=r['Event'],
            white=r['White'],black=r['Black'],result=r['Result'],expected_records=int(r['games']),
            source_records=len(records),status=classify_duplicates(records,int(r['games'])),
            rounds='; '.join(x['Round'] for x in records),
            source_game_numbers='; '.join(x['source_game_number'] for x in records)))
    print('Auditing every changed mapping in the old fuzzy alias cache...', flush=True)
    spec=importlib.util.spec_from_file_location('resolver',ROOT/'scripts/chess/07_resolve_identities.py')
    resolver=importlib.util.module_from_spec(spec);spec.loader.exec_module(resolver)
    db=sqlite3.connect(BASE/'cache/fide_ids/identity_index.sqlite')
    id_cache={}

    def ids(name):
        if name not in id_cache:
            id_cache[name] = {x[0] for x in db.execute('SELECT id FROM players WHERE tokens=?',(resolver.token_key(name),))} if resolver.full_name(name) else set()
        return id_cache[name]

    alias_rows=[]
    for raw,target in aliases.items():
        if raw==target:
            continue
        a,b=ids(raw),ids(target)
        status='unverified_legacy_merge'
        if len(a)==len(b)==1:
            status='different_official_ids' if a!=b else 'same_official_id'
        alias_rows.append(dict(raw=raw,canonical=target,status=status,
                               raw_ids='; '.join(sorted(a)),canonical_ids='; '.join(sorted(b))))
    db.close()
    write(OUT/'self_opponent_analysis.csv',self_rows,['source','date','event','name','status','matching_source_records'])
    write(OUT/'self_opponent_raw_evidence.csv',raw_self_rows,['source_file','source_game_number','Date','UTCDate','Event','Round','White','Black','WhiteFideId','BlackFideId','Result'])
    write(OUT/'duplicate_analysis.csv',duplicate_rows,['category','date','event','white','black','result','expected_records','source_records','status','rounds','source_game_numbers'])
    write(OUT/'legacy_alias_analysis.csv',alias_rows,['raw','canonical','status','raw_ids','canonical_ids'])
    summary={'self_opponents':dict(Counter(r['status'] for r in self_rows)),
             'duplicate_candidates':dict(Counter(r['status'] for r in duplicate_rows)),
             'legacy_aliases':dict(Counter(r['status'] for r in alias_rows)),
             'ratings_changed':False,'records_removed':0,
             'note':'Evidence classification only. Different official IDs flag unsafe old merges; no mapping is changed here.'}
    (OUT/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    print(json.dumps(summary,indent=2))
    print(f'ANALYSIS COMPLETE: {OUT}')


if __name__=='__main__':main()
