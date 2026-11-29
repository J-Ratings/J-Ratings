"""Add explicit historical career heuristics to the saved identity evidence.

This is a draft policy, not an activation. Historical name/career compatibility
is weaker evidence than recorded Elo agreement and is labelled separately.
No PGNs or game histories are rescanned and no games establish identity here.
"""
from collections import Counter, defaultdict
import copy
import hashlib
import importlib.util
import json
from pathlib import Path
import sqlite3

spec = importlib.util.spec_from_file_location('consolidated', Path(__file__).with_name('consolidate_identity_profiles.py'))
c = importlib.util.module_from_spec(spec)
spec.loader.exec_module(c)
BASE = c.BASE
OUT = BASE/'reference/historical_identity_draft'


def career_fits(candidate, anchor):
    """Three-year overlap, with at most two years beyond the reference profile."""
    start, end = [int(day[:4]) for day in candidate]
    first, last = [int(day[:4]) for day in anchor]
    return (start < 1971 and first < 1971 and start >= first-2 and end <= last+2
            and min(end, last)-max(start, first) >= 3)


def overlaps(left, right):
    return max(left[0], right[0]) <= min(left[1], right[1])


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    source = BASE/'reference/consolidated_identity_draft'
    cache_path = source/'evidence_cache.json'
    print('Reusing saved collection references and career/rating evidence. No source scan.', flush=True)
    evidence = json.loads(cache_path.read_text(encoding='utf-8'))
    for key, expected in evidence['receipt']['inputs'].items():
        if c.signature(BASE/key) != expected:
            raise RuntimeError('Evidence is stale: '+key+'. Rerun consolidate_identity_profiles.R first.')
    policy_path = BASE/'reference/identity_resolution/active_policy.json'
    original = policy_path.read_bytes()
    if hashlib.sha256(original).hexdigest() != evidence['receipt']['policy_sha256']:
        raise RuntimeError('Active policy changed since evidence collection')
    policy = json.loads(original)
    names, members, fids = {}, defaultdict(set), defaultdict(set)
    for row in policy['identities']:
        ident = row['player_id']
        names[ident] = row['canonical_name']
        members[ident].add(row['name'])
        if row.get('fide_id'):
            fids[ident].add(str(row['fide_id']))
    alias_ids = {row['name']: row['player_id'] for row in policy['identities']}
    for row in c.r.read(BASE/'reference/identity_resolution_unmerged/resolved_identities.csv'):
        ident = alias_ids.get(row['name'])
        if ident:
            fids[ident].update(x.strip() for x in row.get('source_ids', '').split(';') if x.strip())
    dates, counts = evidence['dates'], evidence['counts']
    opponents = {tuple(pair) for pair in evidence['opponents']}
    db_path = BASE/'cache/fide_ids/identity_index.sqlite'
    db = sqlite3.connect('file:'+db_path.as_posix()+'?mode=ro', uri=True)
    births = {}
    for ident, ids in fids.items():
        known = [db.execute('SELECT birth FROM players WHERE id=?', (fid,)).fetchone() for fid in ids]
        years = [int(row[0]) for row in known if row and row[0]]
        if years:
            births[ident] = max(years)
    db.close()
    birth_conflicts = [dict(player_id=ident, canonical_name=names[ident],
                            fide_ids=';'.join(sorted(fids[ident])), birth_year=birth,
                            first_game=dates[ident][0], last_game=dates[ident][1])
                       for ident, birth in births.items()
                       if ident in dates and int(dates[ident][0][:4]) < birth]
    # A FIDE link contradicted by the profile's dates cannot identify the whole
    # profile. Quarantine that link, preserving its evidence; never invent a new
    # ID or split games at a birth-year boundary. Mixed-person content remains a
    # separate uncertainty, while conservative career matching can still proceed.
    quarantined = {row['player_id'] for row in birth_conflicts}
    for row in birth_conflicts:
        row['classification'] = ('all_games_before_linked_birth' if int(row['last_game'][:4]) < row['birth_year']
                                 else 'profile_spans_linked_birth_requires_content_check')
    for ident in quarantined:
        fids[ident] = set()
        births.pop(ident, None)
    collection_rows = defaultdict(list)
    for row in c.r.read(source/'collection_profiles.csv'):
        collection_rows[row['collection']].append(row)
    decisions = []
    for collection, rows in sorted(collection_rows.items()):
        reference = [rows[0]['label'], rows[0]['subject']]
        roots = [row['player_id'] for row in rows if counts.get(row['player_id'], 0) >= 100
                 and int(dates[row['player_id']][0][:4]) < 1971
                 and int(dates[row['player_id']][1][:4])-int(dates[row['player_id']][0][:4]) >= 10
                 and any(c.relation(names[row['player_id']], ref) == 'full_given_name' for ref in reference)]
        if not roots:
            continue
        root = max(roots, key=lambda ident: (counts[ident], ident))
        if sum(counts[ident] == counts[root] for ident in roots) > 1:
            continue
        for row in rows:
            ident = row['player_id']
            if ident == root:
                continue
            relations = {c.relation(x, y) for x in members[ident] for y in members[root]}
            span = max(int(dates[ident][1][:4]), int(dates[root][1][:4]))-min(int(dates[ident][0][:4]), int(dates[root][0][:4]))
            # A short alias compatible with a different full-name/middle-name
            # identity in the same period is ambiguous, even without a FIDE ID.
            competitors = []
            for other in rows:
                oid = other['player_id']
                if oid in (ident, root) or counts.get(oid, 0) < 10:
                    continue
                if births.get(oid, 0) > int(dates[ident][1][:4]):
                    continue
                if not overlaps(dates[ident], dates[oid]):
                    continue
                rel = c.relation(names[ident], names[oid])
                root_rel = c.relation(names[root], names[oid])
                if rel not in (None, 'conflicting_middle_names') and (
                    root_rel == 'conflicting_middle_names' or
                    (fids[oid] and fids[root] and fids[oid] != fids[root])):
                    competitors.append(oid)
            reason = ('blocked_conflicting_ids' if len(fids[ident] | fids[root]) > 1 else
                      'blocked_middle_names' if 'conflicting_middle_names' in relations else
                      'blocked_self_opponents' if tuple(sorted((ident, root))) in opponents else
                      'blocked_career_span' if span > 80 else
                      'blocked_before_birth' if max(births.get(ident, 0), births.get(root, 0)) > min(int(dates[ident][0][:4]), int(dates[root][0][:4])) else
                      'held_no_direct_name_compatibility' if not relations-{None} else
                      'held_small_sample' if counts[ident] < 10 else
                      'held_incompatible_career' if not career_fits(dates[ident], dates[root]) else
                      'held_competing_namesake' if competitors else 'historical_career_proposal')
            decisions.append(dict(collection=collection, player_a=ident, player_b=root,
                                  name_a=names[ident], name_b=names[root], games_a=counts[ident], games_b=counts[root],
                                  first_a=dates[ident][0], last_a=dates[ident][1], first_b=dates[root][0], last_b=dates[root][1],
                                  competitors=';'.join(names[x] for x in competitors), status=reason))
    # An alias supported by two distinct collection anchors stays unresolved.
    destinations = defaultdict(set)
    for row in decisions:
        if row['status'] == 'historical_career_proposal':
            destinations[row['player_a']].add(row['player_b'])
    for row in decisions:
        if row['status'] == 'historical_career_proposal' and len(destinations[row['player_a']]) > 1:
            row['status'] = 'held_multiple_collection_anchors'
    edges = [(row['player_a'], row['player_b'], 'recorded_rating_profile')
             for row in c.r.read(source/'supported_merges.csv')]
    edges += [(row['player_a'], row['player_b'], 'historical_career_heuristic')
              for row in decisions if row['status'] == 'historical_career_proposal']
    parent = {ident: ident for ident in members}

    def find(ident):
        while parent[ident] != ident:
            parent[ident] = parent[parent[ident]]
            ident = parent[ident]
        return ident

    groups = {ident: {ident} for ident in parent}
    accepted, blocked = [], []
    for a, b, basis in edges:
        left, right = find(a), find(b)
        if left == right:
            continue
        group = groups[left] | groups[right]
        all_ids = set().union(*(fids[ident] for ident in group))
        incompatible = any(c.relation(names[x], names[y]) == 'conflicting_middle_names'
                           for x in group for y in group)
        self_game = any(tuple(sorted((x, y))) in opponents for x in groups[left] for y in groups[right])
        span = max(int(dates[x][1][:4]) for x in group)-min(int(dates[x][0][:4]) for x in group)
        before_birth = max(births.get(x, 0) for x in group) > min(int(dates[x][0][:4]) for x in group)
        if len(all_ids) > 1 or incompatible or self_game or span > 80 or before_birth:
            blocked.append(dict(player_a=a, player_b=b, basis=basis, reason='group_conflict',
                                conflicting_ids=len(all_ids)>1, incompatible_middle_names=incompatible,
                                self_opponent=self_game, career_span=span, before_birth=before_birth))
            continue
        keep = max(group, key=lambda ident: (counts.get(ident, 0), ident))
        for ident in group:
            parent[ident] = keep
        groups.pop(left)
        groups.pop(right)
        groups[keep] = group
        accepted.append(dict(player_a=a, player_b=b, name_a=names[a], name_b=names[b], basis=basis))
    redirects = []
    for ident in names:
        target = find(ident)
        if ident != target:
            redirects.append(dict(player_id=ident, canonical_name=names[ident], target_id=target, target_name=names[target]))
    draft = copy.deepcopy(policy)
    draft['rebuild_work'] = 'full_two_pass_consolidated_identities_v1'
    draft['quarantined_fide_links'] = birth_conflicts
    group_metadata = {}
    metadata_by_group = defaultdict(list)
    for row in policy['identities']:
        metadata_by_group[find(row['player_id'])].append(row)
    for target, group in groups.items():
        # Source ID annotations constrain merging but are not automatically
        # promoted into verified metadata by this preparation.
        valid_ids = {row['fide_id'] for row in metadata_by_group[target]
                     if row['player_id'] not in quarantined and row.get('fide_id')}
        fid = next(iter(valid_ids)) if len(valid_ids) == 1 else ''
        known = next((row for row in metadata_by_group[target] if row['player_id'] not in quarantined
                      and row.get('fide_id') == fid and fid), {})
        group_metadata[target] = dict(fide_id=fid, **{key: known.get(key, '') for key in ('federation', 'flag', 'gender')})
    for row in draft['identities']:
        if row['player_id'] in quarantined:
            for field in ('fide_id', 'federation', 'flag', 'gender'):
                row[field] = ''
        target = find(row['player_id'])
        row['player_id'], row['canonical_name'] = target, names[target]
        row.update(group_metadata[target])
    draft.pop('policy_id', None)
    draft['policy_id'] = hashlib.sha256(json.dumps(draft, sort_keys=True, ensure_ascii=False).encode()).hexdigest()
    # Never allow these well-known namesakes into one transitive group.
    if find(alias_ids['Petrosian, Tigran V']) == find(alias_ids['Petrosian, Tigran L']):
        raise RuntimeError('Petrosian namesake regression')
    c.r.write(OUT/'historical_candidates.csv', decisions,
              ['collection', 'player_a', 'player_b', 'name_a', 'name_b', 'games_a', 'games_b',
               'first_a', 'last_a', 'first_b', 'last_b', 'competitors', 'status'])
    c.r.write(OUT/'accepted_edges.csv', accepted, ['player_a', 'player_b', 'name_a', 'name_b', 'basis'])
    c.r.write(OUT/'redirects.csv', redirects, ['player_id', 'canonical_name', 'target_id', 'target_name'])
    c.r.write(OUT/'existing_birth_id_conflicts.csv', birth_conflicts,
              ['player_id', 'canonical_name', 'fide_ids', 'birth_year', 'first_game', 'last_game', 'classification'])
    (OUT/'blocked_groups.json').write_text(json.dumps(blocked, indent=2), encoding='utf-8')
    (OUT/'identity_policy_draft.json').write_text(json.dumps(draft, ensure_ascii=False), encoding='utf-8')
    summary = dict(historical_decisions=dict(Counter(row['status'] for row in decisions)),
                   accepted_edges_by_basis=dict(Counter(row['basis'] for row in accepted)),
                   profiles_consolidated=len(redirects), blocked_group_merges=len(blocked),
                   existing_birth_id_conflicts=len(birth_conflicts),
                   invalid_fide_links_quarantined=len(quarantined),
                   examples={surname: [row for row in redirects if row['canonical_name'].startswith(surname+',')]
                             for surname in ('Fischer', 'Botvinnik', 'Spassky', 'Keres')},
                   ratings_changed=False, policy_activated=False, ready_for_recalculation=False,
                   note='Historical career matches are heuristics, not verified identities. Draft only; duplicate-record reconciliation is required before activation.',
                   rules='Collection anchor >=100 games over >=10 years starting before 1971. Candidate >=10 games, >=3 years overlapping, within anchor career +/-2 years and starting before 1971. Compatible names, no competing namesake, source-ID conflict, middle-name contradiction, self-opponent, impossible birth or career >80 years. Group safeguards repeated after transitive merges.')
    if policy_path.read_bytes() != original:
        raise RuntimeError('Active policy changed during draft generation')
    (OUT/'summary.json').write_text(json.dumps(summary, indent=2), encoding='utf-8')
    receipt = dict(parent_evidence_receipt=evidence['receipt'],
                   code_sha256=hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
                   evidence_cache_sha256=hashlib.sha256(cache_path.read_bytes()).hexdigest(),
                   source_policy_sha256=hashlib.sha256(original).hexdigest(), sqlite= c.signature(db_path))
    (OUT/'input_receipt.json').write_text(json.dumps(receipt, indent=2), encoding='utf-8')
    print(json.dumps(summary, indent=2))
    print('Reports:', OUT)


if __name__ == '__main__':
    main()
