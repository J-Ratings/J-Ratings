"""Read-only identity audit. Writes reports only; never applies merges or runs Elo."""
import csv
import difflib
import html
import itertools
import json
import re
import unicodedata
from collections import defaultdict
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / 'Chess/pipeline_data'
OUT = DATA / 'reference/duplicates'


def read(path):
    with path.open(encoding='utf-8-sig', newline='') as f:
        yield from csv.DictReader(f)


def clean(value):
    value = unicodedata.normalize('NFKD', value.casefold())
    return ' '.join(re.findall(r'[a-z0-9]+', ''.join(c for c in value if not unicodedata.combining(c))))


def parts(name):
    name = re.sub(r'\s+\(?[A-Z]{3}\)?$', '', name).strip()
    if ',' in name:
        family, given = name.split(',', 1)
    else:
        tokens = name.split()
        # Both this tentative order and the token comparison generate candidates
        # only. They are never authority for merging cultural name conventions.
        if len(tokens) > 1 and len(clean(tokens[-1]).replace(' ', '')) <= 2:
            family, given = ' '.join(tokens[:-1]), tokens[-1]
        else:
            if len(tokens) < 2:
                return '', ''
            family, given = tokens[-1], ' '.join(tokens[:-1])
    return clean(family), clean(given)


def main():
    players = {}
    for path in sorted((DATA / 'Elo').glob('final_ratings_*.csv')):
        for row in read(path):
            p = players.setdefault(row['name'], {'games': 0, 'peak_pool_rating': 0, 'pools': []})
            p['games'] += int(row['games'])
            p['peak_pool_rating'] = max(p['peak_pool_rating'], float(row['rating']))
            p['pools'].append(row['category'])
    ids = defaultdict(set)
    observations = defaultdict(int)
    for filename in ['player_fide_map.csv', 'player_fide_review.csv']:
        for row in read(DATA / 'reference/fide' / filename):
            if row['name'] in players:
                ids[row['name']].add(row['fide_id'])
                observations[row['name'], row['fide_id']] += int(row['observations'])
    metadata = {r['name']: r for r in read(DATA / 'reference/fide/player_metadata.csv')}
    pairs = defaultdict(set)

    def suggest(a, b, reason):
        if a != b:
            pairs[tuple(sorted((a, b)))].add(reason)

    by_id, by_tokens, by_family, fuzzy = (defaultdict(list) for _ in range(4))
    parsed = {}
    for name in players:
        family, given = parsed[name] = parts(name)
        for fid in ids[name]:
            by_id[fid].append(name)
        by_tokens[' '.join(sorted(clean(name).split()))].append(name)
        if family and given:
            by_family[family, given[0]].append(name)
            fuzzy[given.split()[0], family[:2]].append(name)
    for group in by_id.values():
        for a, b in itertools.combinations(group, 2):
            suggest(a, b, 'shared FIDE ID')
    for group in by_tokens.values():
        for a, b in itertools.combinations(group, 2):
            suggest(a, b, 'same normalized name tokens')
    for group in by_family.values():
        for a, b in itertools.combinations(group, 2):
            ga, gb = parsed[a][1], parsed[b][1]
            initials_a = ''.join(t[0] for t in ga.split())
            initials_b = ''.join(t[0] for t in gb.split())
            if ga == gb or ga.replace(' ', '') == initials_b or gb.replace(' ', '') == initials_a or (len(ga) == 1 and gb.startswith(ga)) or (len(gb) == 1 and ga.startswith(gb)):
                suggest(a, b, 'same family name; compatible given name/initials')
            elif difflib.SequenceMatcher(None, ga, gb).ratio() >= .88:
                suggest(a, b, 'same family name; similar given name')
    for group in fuzzy.values():
        for a, b in itertools.combinations(group, 2):
            fa, ga = parsed[a]
            fb, gb = parsed[b]
            if fa != fb and ga == gb and len(fa) >= 4 and len(fb) >= 4 and difflib.SequenceMatcher(None, fa, fb).ratio() >= .86:
                suggest(a, b, 'same given name; similar family spelling')

    wanted = {n for pair in pairs for n in pair}
    context = {n: {'first': '', 'last': '', 'examples': []} for n in wanted}
    opponents = defaultdict(list)
    print(f'{len(players):,} rated identities; {len(pairs):,} candidate pairs. Reading saved histories for evidence...', flush=True)
    for path in sorted((DATA / 'Elo').glob('game_history_*.csv')):
        print(f'  {path.name}', flush=True)
        for row in read(path):
            a, b = row['White'], row['Black']
            pair = tuple(sorted((a, b)))
            if pair in pairs and len(opponents[pair]) < 3:
                opponents[pair].append(f"{row['Date']}: {row['Event']}")
            for name, opponent in [(a, b), (b, a)]:
                if name not in wanted:
                    continue
                c = context[name]
                date = row['Date']
                c['first'] = min(c['first'], date) if c['first'] else date
                c['last'] = max(c['last'], date)
                if len(c['examples']) < 3:
                    c['examples'].append(f"{date}: {row['Event']} vs {opponent}")
    rows = []
    for (a, b), reasons in pairs.items():
        common = ids[a] & ids[b]
        warnings = []
        if len(ids[a]) > 1 or len(ids[b]) > 1:
            warnings.append('multiple source FIDE IDs for an identity')
        if ids[a] and ids[b] and not common:
            warnings.append('different source FIDE IDs')
        if opponents[a, b]:
            warnings.append('names appear as opponents: inspect game before merging')
        ma, mb = metadata.get(a, {}), metadata.get(b, {})
        if ma and mb and ma['fide_id'] != mb['fide_id']:
            warnings.append('different name-verified official FIDE IDs')
        priority = '1: shared ID' if common and not warnings else '2: name match' if not warnings else '3: conflicting evidence'
        row = {'priority': priority, 'name_a': a, 'name_b': b, 'reasons': '; '.join(sorted(reasons)),
               'warnings': '; '.join(warnings), 'shared_fide_ids': '; '.join(sorted(common))}
        for label, name, meta in [('a', a, ma), ('b', b, mb)]:
            p, c = players[name], context[name]
            row.update({f'games_{label}': p['games'], f'latest_rating_max_across_pools_{label}': round(p['peak_pool_rating']),
                        f'pools_{label}': '; '.join(p['pools']), f'first_game_{label}': c['first'], f'last_game_{label}': c['last'],
                        f'fide_ids_{label}': '; '.join(f'{fid} ({observations[name, fid]} observations)' for fid in sorted(ids[name])),
                        f'official_name_{label}': meta.get('official_name', ''),
                        f'game_examples_{label}': ' | '.join(c['examples'])})
        row['opponent_examples'] = ' | '.join(opponents[a, b])
        row['decision'] = ''
        row['canonical_name'] = ''
        row['review_notes'] = ''
        rows.append(row)
    rows.sort(key=lambda r: (r['priority'], -max(r['latest_rating_max_across_pools_a'], r['latest_rating_max_across_pools_b']), -(r['games_a'] + r['games_b']), r['name_a']))
    OUT.mkdir(parents=True, exist_ok=True)
    with (OUT / 'candidate_pairs.csv').open('w', encoding='utf-8-sig', newline='') as f:
        writer = csv.DictWriter(f, fieldnames=list(rows[0]) if rows else ['name_a', 'name_b'])
        writer.writeheader()
        writer.writerows(rows)
    # A standalone, searchable local review page. Names remain stored identities.
    cards = []
    for r in rows:
        details = ''.join(f'<dt>{html.escape(k)}</dt><dd>{html.escape(str(v))}</dd>' for k, v in r.items() if v != '' and k not in ['name_a', 'name_b'])
        cards.append(f'<details><summary>{html.escape(r["priority"])} · <b>{html.escape(r["name_a"])}</b> ↔ <b>{html.escape(r["name_b"])}</b> · {r["games_a"]:,} / {r["games_b"]:,} games</summary><dl>{details}</dl></details>')
    (OUT / 'review.html').write_text('''<!doctype html><meta charset="utf-8"><title>Chess duplicate review</title>
<style>body{font:16px system-ui;max-width:1200px;margin:30px auto;background:#151a22;color:#ddd}input{font:inherit;padding:12px;width:95%;margin:15px 0}details{padding:14px;border-bottom:1px solid #46505e}summary{cursor:pointer}dt{font-weight:bold;margin-top:10px}dd{overflow-wrap:anywhere}</style>
<h1>Chess duplicate candidates</h1><p>Suggestions only: no identities or ratings have been changed. Shared IDs can contain source errors. Initials and similar names require review. Game counts sum the four pools; ratings below are latest saved ratings, not career peaks.</p>
<p>Use candidate_pairs.csv to record decisions (merge / keep separate / unsure), canonical name and notes. Rerunning this report overwrites its outputs; save edited decisions separately.</p>
<input id="search" placeholder="Search names, FIDE IDs, evidence or warnings…"><p id="count"></p>''' + '\n'.join(cards) + '''<script>const items=[...document.querySelectorAll('details')];function filter(){const q=document.querySelector('input').value.toLowerCase();let n=0;for(const item of items){item.hidden=!item.textContent.toLowerCase().includes(q);if(!item.hidden)n++;}document.getElementById('count').textContent=n+' candidate pairs';}document.querySelector('input').addEventListener('input',filter);filter();</script>''', encoding='utf-8')
    counts = {p: sum(r['priority'] == p for r in rows) for p in sorted({r['priority'] for r in rows})}
    (OUT / 'summary.json').write_text(json.dumps({'rated_identities': len(players), 'candidate_pairs': len(rows), 'priorities': counts}, indent=2), encoding='utf-8')
    print(json.dumps(counts, indent=2))
    print(f'Report: {OUT / "review.html"}')


if __name__ == '__main__':
    main()
