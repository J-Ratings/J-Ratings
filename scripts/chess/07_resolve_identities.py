"""Offline, conservative identity proposals. Never changes aliases, Elo or site JSON."""
import csv
import argparse
from collections import defaultdict
from datetime import datetime, timezone
import hashlib
import html
import importlib.util
import json
from pathlib import Path
import re
import sqlite3
import statistics
import unicodedata
import xml.etree.ElementTree as ET
import zipfile

ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT / 'Chess/pipeline_data'
OUT = BASE / 'reference/identity_resolution'
INPUTS = BASE / 'Elo'
VERSION = '2'
_spec = importlib.util.spec_from_file_location('chess_fide_metadata', ROOT / 'scripts/chess/05_fide_metadata.py')
_metadata = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_metadata)
COUNTRY_CODES = set(_metadata.FEDERATIONS) | {'URS', 'YUG', 'FRG', 'GDR', 'TCH', 'SCG'}


def read(path):
    with path.open(encoding='utf-8-sig', newline='') as f:
        yield from csv.DictReader(f)


def write(path, rows, fields):
    with path.open('w', encoding='utf-8-sig', newline='') as f:
        w = csv.DictWriter(f, fieldnames=fields, extrasaction='ignore')
        w.writeheader()
        w.writerows(rows)


def normalized(name):
    # Repair only reversible UTF-8/Latin-1 mojibake, never guess missing letters.
    if any(c in name for c in ('Ã', 'Â', 'Å')):
        try:
            repaired = name.encode('latin1').decode('utf-8')
            if '\ufffd' not in repaired:
                name = repaired
        except (UnicodeError, ValueError):
            pass
    name = name.strip()
    suffix = re.search(r'\s+\(?([A-Z]{3})\)?$', name)
    if suffix and suffix[1] in COUNTRY_CODES:
        name = name[:suffix.start()]
    name = unicodedata.normalize('NFKD', name.casefold())
    name = name.translate(str.maketrans({'ł': 'l', 'ø': 'o', 'đ': 'd', 'ß': 'ss', 'ı': 'i'}))
    return ' '.join(re.findall('[a-z]+', ''.join(c for c in name if not unicodedata.combining(c))))


def token_key(name):
    return ' '.join(sorted(normalized(name).split()))


def full_name(name):
    tokens = normalized(name).split()
    return '\ufffd' not in name and len(tokens) >= 2 and all(len(t) > 1 for t in tokens)


def family_initials(name):
    if ',' in name:
        family, given = name.split(',', 1)
    else:
        tokens = name.split()
        if len(tokens) < 2:
            return None
        if len(tokens[-1].strip('.')) <= 2:
            family, given = ' '.join(tokens[:-1]), tokens[-1]
        elif len(tokens[0].strip('.')) <= 2:
            family, given = ' '.join(tokens[1:]), tokens[0]
        else:
            return None
    raw = re.sub(r'[^A-Za-z]', '', given)
    bits = normalized(given).split()
    if not bits or not (all(len(t) == 1 for t in bits) or (len(raw) <= 2 and raw.isupper())):
        return None
    return normalized(family), ''.join(bits)


def official_index():
    archive = BASE / 'cache/fide_ids/official_players.zip'
    signature = hashlib.sha256(archive.read_bytes()).hexdigest()
    path = BASE / 'cache/fide_ids/identity_index.sqlite'
    db = sqlite3.connect(path)
    db.row_factory = sqlite3.Row
    db.execute('CREATE TABLE IF NOT EXISTS receipt (signature TEXT, version TEXT)')
    receipt = db.execute('SELECT signature, version FROM receipt').fetchone()
    if receipt and tuple(receipt) == (signature, VERSION):
        return db, signature
    print('Indexing the cached official FIDE list...', flush=True)
    db.execute('DROP TABLE IF EXISTS players')
    db.execute('CREATE TABLE players (id TEXT PRIMARY KEY, name TEXT, federation TEXT, gender TEXT, birth INTEGER, tokens TEXT, family TEXT, initials TEXT)')
    batch = []
    with zipfile.ZipFile(archive) as z:
        names = [n for n in z.namelist() if n.lower().endswith('.xml')]
        if len(names) != 1:
            raise ValueError('Unexpected FIDE archive layout')
        with z.open(names[0]) as f:
            stream = ET.iterparse(f, events=('start', 'end'))
            _, root = next(stream)
            for event, player in stream:
                if event != 'end' or player.tag.lower() != 'player':
                    continue
                name = (player.findtext('name') or '').strip()
                family, _, given = name.partition(',')
                born = player.findtext('birthday') or ''
                batch.append((player.findtext('fideid'), name, player.findtext('country') or '',
                    {'M': 'male', 'F': 'female'}.get(player.findtext('sex'), ''),
                    int(born) if born.isdigit() else None, token_key(name),
                    normalized(family) if given else '', ''.join(t[0] for t in normalized(given).split())))
                if len(batch) >= 10000:
                    db.executemany('INSERT INTO players VALUES (?,?,?,?,?,?,?,?)', batch)
                    batch.clear()
                player.clear()
                root.clear()
    db.executemany('INSERT INTO players VALUES (?,?,?,?,?,?,?,?)', batch)
    db.execute('CREATE INDEX tokens_index ON players(tokens)')
    db.execute('CREATE INDEX family_index ON players(family)')
    db.execute('DELETE FROM receipt')
    db.execute('INSERT INTO receipt VALUES (?,?)', (signature, VERSION))
    db.commit()
    return db, signature


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    db, archive_hash = official_index()
    players = {}
    for path in sorted(INPUTS.glob('final_ratings_*.csv')):
        for r in read(path):
            p = players.setdefault(r['name'], {'games': 0, 'pools': [], 'max_rating': 0})
            p['games'] += int(r['games'])
            p['pools'].append(r['category'])
            p['max_rating'] = max(p['max_rating'], int(r['rating']))
    ids = defaultdict(lambda: defaultdict(lambda: {'observations': 0, 'files': set()}))
    for r in read(BASE / 'reference/fide/player_fide_evidence.csv'):
        name = r['normalized_name'] if r.get('normalized_name') in players else r['name']
        if name in players:
            proof = ids[name][r['fide_id']]
            proof['observations'] += int(r['observations'])
            proof['files'].add(r['source_file'])
    context = {n: {'first': '', 'last': '', 'elos': defaultdict(list)} for n in players}
    print(f'Reading saved game context for {len(players):,} identities...', flush=True)
    for path in sorted(INPUTS.glob('game_history_*.csv')):
        for r in read(path):
            for name, elo in ((r['White'], r['WhiteElo']), (r['Black'], r['BlackElo'])):
                if name not in context:
                    continue
                c = context[name]; date = r['Date']
                c['first'] = min(c['first'], date) if c['first'] else date
                c['last'] = max(c['last'], date)
                if 'classical' in path.name:
                    try:
                        value = float(elo)
                        if 1000 <= value <= 3500:
                            c['elos'][date[:4]].append(value)
                    except ValueError:
                        pass
    def alive(record, name):
        year = int(context[name]['first'][:4]) if context[name]['first'] else None
        return not (year and record['birth'] and year < record['birth'])

    resolved = {}; reasons = {}; candidates = {}; rejected = {}; excluded_birth_ids = {}
    def accept(name, record, reason):
        if not alive(record, name):
            rejected[name] = 'recorded games predate official birth year'
            return False
        resolved[name] = dict(record); reasons[name] = reason
        return True

    # First establish anchors from repeated source IDs or unique full official names.
    for name in players:
        if len(ids[name]) > 1:
            rejected[name] = 'conflicting source FIDE IDs'
            continue
        if ids[name]:
            fid, proof = next(iter(ids[name].items()))
            record = db.execute('SELECT * FROM players WHERE id=?', (fid,)).fetchone()
            if not record:
                rejected[name] = 'source ID absent from cached official list'
                continue
            agrees = full_name(name) and token_key(name) == record['tokens']
            if proof['observations'] >= 2 and agrees:
                accept(name, record, 'repeated PGN ID + full official name')
            elif proof['observations'] >= 3 and len(proof['files']) >= 2:
                abbreviated = family_initials(name)
                compatible = abbreviated and abbreviated[0] == record['family'] and record['initials'].startswith(abbreviated[1])
                if compatible:
                    accept(name, record, 'repeated PGN ID across files + compatible initials')
                else:
                    rejected[name] = 'source ID needs independent name confirmation'
            else:
                rejected[name] = 'insufficient or mismatching source-ID evidence'
            continue
        if full_name(name):
            raw_matches = list(db.execute('SELECT * FROM players WHERE tokens=?', (token_key(name),)))
            matches = [r for r in raw_matches if alive(r, name)]
            excluded_birth_ids[name] = [r['id'] for r in raw_matches if not alive(r, name)]
            if len(matches) == 1:
                accept(name, matches[0], 'unique full official name (accents/order normalized)')
            elif matches:
                candidates[name] = matches
                rejected[name] = 'multiple official IDs share this full name'
            elif raw_matches:
                rejected[name] = 'recorded games predate official birth year'

    anchors = defaultdict(list)
    for name, record in resolved.items():
        anchors[record['id']].append(name)

    # Initials never win on surname similarity alone. Require a unique viable
    # official candidate plus multi-year, recorded-rating support from an anchor.
    for name in players.keys() - resolved.keys():
        if ids[name] or name in candidates:
            continue
        abbreviated = family_initials(name)
        if not abbreviated:
            rejected.setdefault(name, 'no conservative full-name/initial match')
            continue
        family, initials = abbreviated
        raw_matches = [r for r in db.execute('SELECT * FROM players WHERE family=?', (family,))
                       if r['initials'].startswith(initials)]
        matches = [r for r in raw_matches if alive(r, name)]
        excluded_birth_ids[name] = [r['id'] for r in raw_matches if not alive(r, name)]
        candidates[name] = matches
        if len(matches) != 1:
            rejected[name] = 'ambiguous initials' if matches else 'no official initials match'
            continue
        record = matches[0]
        supporting = set()
        differences = []
        for anchor in anchors[record['id']]:
            for year in context[name]['elos'].keys() & context[anchor]['elos'].keys():
                a, b = context[name]['elos'][year], context[anchor]['elos'][year]
                if len(a) >= 2 and len(b) >= 2:
                    difference = abs(statistics.median(a) - statistics.median(b))
                    differences.append(difference)
                    if difference <= 100:
                        supporting.add(year)
        if len(supporting) >= 2 and (not differences or max(differences) <= 200):
            accept(name, record, f'unique official initials + birth-year check + recorded-rating agreement in {len(supporting)} years')
        else:
            rejected[name] = 'initials need stronger multi-year game context'

    # Whole-group conflict check, including transitive aliases. No accepted
    # identity group may contain the opponents of a saved game.
    conflicts = []
    blocked_ids = set()
    print('Checking proposed groups against every saved opponent pair...', flush=True)
    for path in sorted(INPUTS.glob('game_history_*.csv')):
        for r in read(path):
            a, b = r['White'], r['Black']
            if a != b and a in resolved and b in resolved and resolved[a]['id'] == resolved[b]['id']:
                fid = resolved[a]['id']; blocked_ids.add(fid)
                conflicts.append({'fide_id': fid, 'name_a': a, 'name_b': b, 'date': r['Date'], 'event': r['Event'], 'pool': path.stem})
    for name in list(resolved):
        if resolved[name]['id'] in blocked_ids:
            rejected[name] = 'proposed identity group contains saved opponents'
            candidates[name] = [resolved.pop(name)]

    # A textual canonical name must not collapse two distinct official IDs.
    canon = defaultdict(set)
    for record in resolved.values():
        canon[record['name']].add(record['id'])
    collisions = {n: sorted(v) for n, v in canon.items() if len(v) > 1}
    for name in list(resolved):
        if resolved[name]['name'] in collisions:
            rejected[name] = 'same canonical name belongs to distinct official IDs'
            candidates[name] = [resolved.pop(name)]
    occupied = set()
    for record in resolved.values():
        target = record['name']
        if target in players and (target not in resolved or resolved[target]['id'] != record['id']):
            occupied.add(record['id'])
    for name in list(resolved):
        if resolved[name]['id'] in occupied:
            rejected[name] = 'canonical target is an unresolved or different existing identity'
            candidates[name] = [resolved.pop(name)]

    rows = []; aliases = []; metadata = []; unresolved = []
    for name in sorted(players):
        record = resolved.get(name)
        p = players[name]; c = context[name]
        row = {'name': name, 'games': p['games'], 'pools': '; '.join(p['pools']),
               'first_game': c['first'], 'last_game': c['last'],
               'status': 'accepted_proposal' if record else 'unresolved',
               'identity_key': f"fide:{record['id']}" if record else '',
               'fide_id': record['id'] if record else '', 'canonical_name': record['name'] if record else '',
               'reason': reasons[name] if record else rejected.get(name, 'no conservative match'),
               'source_ids': '; '.join(ids[name]),
               'excluded_birth_ids': '; '.join(excluded_birth_ids.get(name, [])),
               'candidate_ids': '; '.join(str(r['id']) for r in candidates.get(name, [])),
               'candidate_names': '; '.join(str(r['name']) for r in candidates.get(name, []))}
        rows.append(row)
        if record:
            if name != record['name']:
                aliases.append({'alias': name, 'canonical_name': record['name'], 'fide_id': record['id'], 'reason': reasons[name]})
            metadata.append({'name': name, 'canonical_name': record['name'], 'fide_id': record['id'],
                'federation': record['federation'], 'gender': record['gender'], 'birth_year': record['birth'] or '',
                'flag': _metadata.FEDERATIONS.get(record['federation'], '') if
                    (ROOT / 'flags' / f"{_metadata.FEDERATIONS.get(record['federation'], '')}.svg").exists() else '',
                'reason': reasons[name]})
        else:
            unresolved.append(row)
    write(OUT / 'resolved_identities.csv', rows, list(rows[0]))
    write(OUT / 'alias_proposals.csv', aliases, ['alias', 'canonical_name', 'fide_id', 'reason'])
    write(OUT / 'metadata_proposals.csv', metadata, ['name', 'canonical_name', 'fide_id', 'federation', 'flag', 'gender', 'birth_year', 'reason'])
    write(OUT / 'unresolved_identities.csv', unresolved, list(rows[0]))
    write(OUT / 'opponent_conflicts.csv', conflicts, ['fide_id', 'name_a', 'name_b', 'date', 'event', 'pool'])
    old_metadata = {r['name'] for r in read(BASE / 'reference/fide/player_metadata.csv')}
    groups = defaultdict(list)
    for name, record in resolved.items():
        groups[record['id']].append(name)
    merge_groups = [{'fide_id': fid, 'canonical_name': resolved[names[0]]['name'],
                     'identities': len(names), 'combined_games': sum(players[n]['games'] for n in names),
                     'names': ' | '.join(sorted(names))} for fid, names in groups.items() if len(names) > 1]
    merge_groups.sort(key=lambda r: (-r['combined_games'], r['fide_id']))
    write(OUT / 'merge_groups.csv', merge_groups, ['fide_id', 'canonical_name', 'identities', 'combined_games', 'names'])
    summary = {'generated_at': datetime.now(timezone.utc).isoformat(), 'official_archive_sha256': archive_hash,
        'rated_identities': len(players), 'accepted_identity_proposals': len(resolved),
        'distinct_fide_ids': len({r['id'] for r in resolved.values()}), 'alias_proposals': len(aliases),
        'unresolved': len(unresolved), 'blocked_identity_groups': len(blocked_ids), 'conflicting_games': len(conflicts),
        'canonical_name_collision_groups': len(collisions),
        'occupied_target_groups': len(occupied),
        'merge_groups': len(merge_groups), 'identities_consolidated': len(resolved) - len(groups),
        'new_metadata_proposals': sum(n not in old_metadata for n in resolved),
        'changed_ratings': False, 'applied_aliases': False,
        'rules': ['unique full official name or repeated ID with compatible name',
                  'initials require one viable official ID and multi-year recorded-rating support',
                  'conflicting source IDs, birth-year contradictions and opponent collisions held unresolved']}
    (OUT / 'summary.json').write_text(json.dumps(summary, indent=2), encoding='utf-8')
    input_paths = [*sorted(INPUTS.glob('final_ratings_*.csv')),
                   *sorted(INPUTS.glob('game_history_*.csv')),
                   BASE / 'reference/fide/player_fide_evidence.csv']
    receipt = {'resolver_sha256': hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
               'official_archive_sha256': archive_hash,
               'inputs': {str(p.relative_to(BASE)): {'bytes': p.stat().st_size, 'mtime_ns': p.stat().st_mtime_ns} for p in input_paths}}
    (OUT / 'input_receipt.json').write_text(json.dumps(receipt, indent=2), encoding='utf-8')
    cards = []
    for r in sorted(rows, key=lambda r: (r['status'], -players[r['name']]['max_rating'], -r['games'])):
        details = ''.join(f'<dt>{html.escape(k)}</dt><dd>{html.escape(str(v))}</dd>' for k, v in r.items() if v != '')
        cards.append(f'<details><summary>{html.escape(r["name"])} → {html.escape(r["canonical_name"] or "unresolved")} · {html.escape(r["status"])} · {r["games"]:,} games</summary><dl>{details}</dl></details>')
    (OUT / 'audit.html').write_text('''<!doctype html><meta charset="utf-8"><title>Chess identity audit</title>
<style>body{font:16px system-ui;max-width:1200px;margin:30px auto;background:#151a22;color:#ddd}input,select{font:inherit;padding:10px}details{padding:12px;border-bottom:1px solid #46505e}dt{font-weight:bold;margin-top:8px}dd{overflow-wrap:anywhere}summary{cursor:pointer}</style>
<h1>Automatic Chess identity audit</h1><p>Offline proposals only. No aliases, ratings or website metadata have been changed. Unresolved players remain separate. Current official federation is not historical nationality.</p><pre>''' + html.escape(json.dumps(summary, indent=2)) + '''</pre><input id="q" placeholder="Search names, IDs or reasons"><select id="status"><option value="">All</option><option>accepted_proposal</option><option>unresolved</option></select><p id="count"></p>''' + '\n'.join(cards) + '''<script>const cards=[...document.querySelectorAll('details')];function filter(){let n=0;const q=document.getElementById('q').value.toLowerCase(),s=document.getElementById('status').value;for(const c of cards){c.hidden=!c.textContent.toLowerCase().includes(q)||(s&&!c.textContent.includes(s));if(!c.hidden)n++;}document.getElementById('count').textContent=n+' identities';}document.querySelector('input').oninput=filter;document.querySelector('select').onchange=filter;filter();</script>''', encoding='utf-8')
    db.close()
    print(json.dumps(summary, indent=2))
    print(f'Audit: {OUT / "audit.html"}')


if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('--inputs', type=Path)
    parser.add_argument('--output', type=Path)
    args = parser.parse_args()
    if args.inputs:
        INPUTS = args.inputs.resolve()
    if args.output:
        OUT = args.output.resolve()
    main()
