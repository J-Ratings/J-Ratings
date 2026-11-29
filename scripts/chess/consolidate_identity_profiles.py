"""Build a collection-anchored identity draft; never change live ratings or policy.

Collection labels generate candidates, not proof of identity. Original recorded
ratings can support a merge. Historical candidates without those ratings remain
explicitly unresolved rather than being silently treated as different people.
"""
from collections import Counter, defaultdict
import csv
import hashlib
import importlib.util
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT / 'Chess/pipeline_data'
OUT = BASE / 'reference/consolidated_identity_draft'


def module(name, filename):
    spec = importlib.util.spec_from_file_location(name, ROOT/'scripts/chess'/filename)
    value = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(value)
    return value


m = module('middle', 'audit_middle_names.py')
p = m.p
r = m.r


def parts(name):
    """Keep initials, but never erase numeric namesake disambiguators."""
    name = re.sub(r'\s*\((?:wh|bl)\)\s*$', '', name, flags=re.I)
    name = re.sub(r'\s+\(?(?:'+'|'.join(sorted(r.COUNTRY_CODES | {'FID', 'CFR'}))+r')\)?$', '', name)
    if re.search(r'\d|\ufffd|\?', name):
        return []
    if ',' in name:
        family, given = name.split(',', 1)
        bits = r.normalized(given).split()
        return [(r.normalized(family), bits[0], tuple(bits[1:]))] if bits else []
    words = r.normalized(name).split()
    if len(words) < 2:
        return []
    return [(words[-1], words[0], tuple(words[1:-1])),
            (words[0], words[1], tuple(words[2:]))]


def first_compatible(a, b):
    return a == b or (len(a) == 1 and b.startswith(a)) or (len(b) == 1 and a.startswith(b))


def relation(left, right):
    matches = [(a, b) for a in parts(left) for b in parts(right)
               if a[0] == b[0] and first_compatible(a[1], b[1])]
    if not matches:
        return None
    if any(not m.compatible(a[2], b[2]) for a, b in matches):
        return 'conflicting_middle_names'
    return 'initial' if any(len(a[1]) == 1 or len(b[1]) == 1 for a, b in matches) else 'full_given_name'


def signature(path):
    stat = path.stat()
    return dict(bytes=stat.st_size, mtime_ns=stat.st_mtime_ns)


def headers(path):
    """Stream tags only. Moves are deliberately not identity evidence."""
    current = {}
    tag = re.compile(r'^\[(\w+)\s+"(.*)"\]\s*$')
    with path.open(encoding='utf-8-sig', errors='replace') as stream:
        for line in stream:
            if not line.startswith('['):
                continue
            hit = tag.match(line.strip())
            if not hit:
                continue
            if hit[1] == 'Event' and current:
                yield current
                current = {}
            current[hit[1]] = hit[2]
    if current:
        yield current


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    policy_path = BASE/'reference/identity_resolution/active_policy.json'
    policy_raw = policy_path.read_bytes()
    policy = json.loads(policy_raw)
    aliases = {row['name']: row for row in policy['identities']}
    members = defaultdict(set)
    fids = defaultdict(set)
    names = {}
    for row in aliases.values():
        ident = row['player_id']
        members[ident].add(row['name'])
        names[ident] = row['canonical_name']
        if row.get('fide_id'):
            fids[ident].add(str(row['fide_id']))
    source_ids_path = BASE/'reference/identity_resolution_unmerged/resolved_identities.csv'
    if not source_ids_path.exists():
        raise RuntimeError('Missing original source-ID evidence; refusing to propose merges')
    for row in r.read(source_ids_path):
        subject = aliases.get(row['name'])
        if subject:
            fids[subject['player_id']].update(
                value.strip() for value in row.get('source_ids', '').split(';') if value.strip())
    catalogue_dir = BASE/'imports/pgnmentor/catalogue_assessment'
    catalogue = list(r.read(catalogue_dir/'catalogue.csv'))
    manifest = json.loads((catalogue_dir/'download_manifest.json').read_text(encoding='utf-8'))
    paths = []
    for entry in catalogue:
        item = manifest['files'][entry['collection']]
        if item['status'] != 'complete':
            raise RuntimeError('Finish collection download: '+entry['collection'])
        path = BASE/Path(item['path'].replace('\\', '/'))
        paths.append((entry, path, item['sha256']))
    histories = sorted((BASE/'Elo').glob('game_history_*.csv'))
    if not histories:
        raise RuntimeError('No current game histories found')
    inputs = {str(path.relative_to(BASE)): signature(path) for path in
              [policy_path, source_ids_path, catalogue_dir/'catalogue.csv', catalogue_dir/'download_manifest.json'] +
              histories + [path for _, path, _ in paths]}
    receipt = dict(inputs=inputs, policy_sha256=hashlib.sha256(policy_raw).hexdigest(),
                   code_sha256=hashlib.sha256(Path(__file__).read_bytes()).hexdigest())
    cache_path = OUT/'evidence_cache.json'
    cache = json.loads(cache_path.read_text(encoding='utf-8')) if cache_path.exists() else {}
    if cache.get('receipt') == receipt:
        print('Reusing unchanged collection and original-rating evidence.', flush=True)
        anchors, context, dates, counts, opponents = [cache[key] for key in
            ('anchors', 'context', 'dates', 'counts', 'opponents')]
    else:
        print('Reading downloaded collection headers and original source ratings. No downloads or rating passes.', flush=True)
        anchors = []
        for index, (entry, path, digest) in enumerate(paths, 1):
            if hashlib.sha256(path.read_bytes()).hexdigest() != digest:
                raise RuntimeError('Downloaded collection checksum changed: '+str(path))
            observed = Counter()
            for h in headers(path):
                for side in ('White', 'Black'):
                    name = h.get(side, '')
                    if relation(name, entry['name']) not in (None, 'conflicting_middle_names'):
                        observed[name] += 1
            # A collection's dominant compatible subject is a reference spelling,
            # never an assertion that every same-surname opponent is that person.
            dominant = observed.most_common(1)
            anchors.append(dict(collection=entry['collection'], label=entry['name'],
                                subject=dominant[0][0] if dominant else '',
                                observed_subject_records=dominant[0][1] if dominant else 0))
            if index % 50 == 0:
                print(f'Read {index}/{len(paths)} collection references.', flush=True)
        context = defaultdict(lambda: defaultdict(list))
        dates, counts, opponents = {}, Counter(), set()
        for path in histories:
            print('Reading '+path.name, flush=True)
            with path.open(encoding='utf-8-sig', newline='') as stream:
                reader = csv.reader(stream)
                head = next(reader)
                di, wi, bi, we, be = [head.index(key) for key in ('Date', 'White', 'Black', 'WhiteElo', 'BlackElo')]
                for row in reader:
                    left, right = aliases.get(row[wi]), aliases.get(row[bi])
                    if left and right:
                        opponents.add(tuple(sorted((left['player_id'], right['player_id']))))
                    for subject, ei in ((left, we), (right, be)):
                        if not subject:
                            continue
                        ident, day = subject['player_id'], row[di]
                        if not day[:4].isdigit():
                            continue
                        counts[ident] += 1
                        old = dates.get(ident, [day, day])
                        dates[ident] = [min(old[0], day), max(old[1], day)]
                        if 'classical' in path.name:
                            try:
                                value = float(row[ei])
                            except ValueError:
                                continue
                            if 1000 <= value <= 3500:
                                context[ident][day[:4]].append(value)
        opponents = sorted([list(pair) for pair in opponents])
        cache = dict(receipt=receipt, anchors=anchors, context=context,
                     dates=dates, counts=counts, opponents=opponents)
        # Guard against a concurrent rebuild before persisting evidence.
        if any(signature(BASE/key) != value for key, value in inputs.items()):
            raise RuntimeError('Inputs changed during audit. Wait for the running build to finish.')
        cache_path.write_text(json.dumps(cache), encoding='utf-8')
    opponent_pairs = {tuple(pair) for pair in opponents}
    families = defaultdict(set)
    for ident in counts:
        for name in members[ident]:
            for family, _, _ in parts(name):
                families[family].add(ident)
    candidates = {}
    anchor_rows = []
    for anchor in anchors:
        reference_names = [anchor['label'], anchor['subject']]
        pool = set()
        for reference in reference_names:
            for family, _, _ in parts(reference):
                pool.update(families[family])
        matched = []
        for ident in sorted(pool):
            relations = {relation(name, reference) for name in members[ident] for reference in reference_names}
            if relations - {None, 'conflicting_middle_names'}:
                matched.append(ident)
                anchor_rows.append(dict(**anchor, player_id=ident, canonical_name=names[ident],
                                        games=counts[ident], first=dates[ident][0], last=dates[ident][1]))
        for index, a in enumerate(matched):
            for b in matched[index+1:]:
                candidates.setdefault((a, b), set()).add(anchor['collection'])
    # Include middle-name families without a dedicated collection as well.
    for family, ids in families.items():
        if len(ids) > 100:
            continue
        ids = sorted(ids)
        for index, a in enumerate(ids):
            for b in ids[index+1:]:
                if relation(names[a], names[b]) is not None:
                    candidates.setdefault((a, b), set())
    decisions = []
    supported_neighbors = defaultdict(set)
    for (a, b), references in sorted(candidates.items()):
        rels = {relation(x, y) for x in members[a] for y in members[b]}
        proof = p.agreement(context.get(a, {}), context.get(b, {}))
        span = max(int(dates[a][1][:4]), int(dates[b][1][:4])) - min(int(dates[a][0][:4]), int(dates[b][0][:4]))
        status = ('blocked_conflicting_ids' if len(fids[a] | fids[b]) > 1 else
                  'blocked_middle_names' if 'conflicting_middle_names' in rels else
                  'blocked_self_opponents' if (a, b) in opponent_pairs else
                  'blocked_career_span' if span > 80 else
                  'held_reference_only' if not rels - {None} else
                  'supported' if proof['supported'] else 'held_insufficient_original_ratings')
        row = dict(player_a=a, player_b=b, name_a=names[a], name_b=names[b],
                   games_a=counts[a], games_b=counts[b], first_a=dates[a][0], last_a=dates[a][1],
                   first_b=dates[b][0], last_b=dates[b][1], collections=';'.join(sorted(references)),
                   status=status, **proof)
        decisions.append(row)
        if status == 'supported':
            supported_neighbors[a].add(b)
            supported_neighbors[b].add(a)
    proposals = []
    for row in decisions:
        if row['status'] == 'supported':
            a, b = row['player_a'], row['player_b']
            if len(supported_neighbors[a]) == len(supported_neighbors[b]) == 1:
                row['status'] = 'supported_unique_pair'
                proposals.append(row)
            else:
                row['status'] = 'held_multiple_supported_candidates'
    fields = ['player_a', 'player_b', 'name_a', 'name_b', 'games_a', 'games_b',
              'first_a', 'last_a', 'first_b', 'last_b', 'collections', 'status',
              'years', 'median_difference', 'max_difference', 'supported']
    r.write(OUT/'candidate_decisions.csv', decisions, fields)
    r.write(OUT/'supported_merges.csv', proposals, fields)
    r.write(OUT/'collection_profiles.csv', anchor_rows,
            ['collection', 'label', 'subject', 'observed_subject_records', 'player_id', 'canonical_name', 'games', 'first', 'last'])
    # Every prominent collection with several profiles is visible, including
    # candidates lacking original Elo. Completion must not conceal those cases.
    focus = [row for row in decisions if row['collections']]
    r.write(OUT/'collection_duplicate_report.csv', focus, fields)
    petro_v = aliases.get('Petrosian, Tigran V', {}).get('player_id')
    petro_l = aliases.get('Petrosian, Tigran L', {}).get('player_id')
    if petro_v and petro_l:
        assert petro_v != petro_l and not any({row['player_a'], row['player_b']} == {petro_v, petro_l} for row in proposals)
    summary = dict(collections=len(anchors), candidate_pairs=len(decisions), supported_merges=len(proposals),
                   decisions=dict(Counter(row['status'] for row in decisions)),
                   collection_pairs_needing_evidence=sum(row['status'].startswith('held_') for row in focus),
                   example_results=[row for row in focus if set(row['collections'].split(';')) & {'Fischer', 'Botvinnik', 'Spassky', 'Keres'}],
                   policy_activated=False, ratings_changed=False,
                   ready_for_recalculation=False,
                   note='Draft evidence only. Collection membership generates candidates, not identity proof. Supported merges still require source-ID and duplicate-record reconciliation before activation. Held historical candidates remain visible.')
    (OUT/'summary.json').write_text(json.dumps(summary, indent=2), encoding='utf-8')
    (OUT/'input_receipt.json').write_text(json.dumps(receipt, indent=2), encoding='utf-8')
    print(json.dumps({key: value for key, value in summary.items() if key != 'example_results'}, indent=2))
    print('Reports:', OUT, flush=True)


if __name__ == '__main__':
    main()
