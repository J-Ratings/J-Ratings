"""Reconcile duplicate copies after identity changes; never establish identity."""
import argparse
from collections import Counter, defaultdict
import importlib.util
import json
from pathlib import Path

spec = importlib.util.spec_from_file_location('boards', Path(__file__).with_name('11_verify_remaining_games.py'))
b = importlib.util.module_from_spec(spec)
spec.loader.exec_module(b)


def decide(records, sources):
    by_lookup = defaultdict(list)
    for row in sources:
        by_lookup[row['EvidenceLookupGroup']].append(row)
    assigned, held = [], []
    for record in records:
        options = by_lookup[record['EvidenceLookupGroup']]
        if not options or any(not row['_proof']['legal'] for row in options):
            return 'NEEDS_CHECKS', 'Missing or illegal source support; nothing in this group removed', []
        signatures = {(row['_proof']['hash'], row['EvidenceRound'] if b.known_round(row['EvidenceRound']) else '') for row in options}
        if len(signatures) != 1 or min(row['_proof']['plies'] for row in options) < 20:
            held.append(record)
            continue
        trajectory, round_number = next(iter(signatures))
        assigned.append((record, trajectory, round_number))
    trajectories = defaultdict(list)
    for record, trajectory, round_number in assigned:
        trajectories[trajectory].append((record, round_number))
    exclusions = []
    for trajectory, items in trajectories.items():
        known = {round_number for _, round_number in items if round_number}
        buckets = defaultdict(list)
        for record, round_number in items:
            if not round_number and len(known) > 1:
                held.append(record)
                continue
            buckets[round_number or next(iter(known), '')].append(record)
        for bucket in buckets.values():
            keep = min(bucket, key=lambda row: (not row['SourceFile'].startswith('pgnmentor__'), int(row['CleanupInputRow'])))
            exclusions.extend(dict(CleanupInputRow=row['CleanupInputRow'], EvidenceKeptRow=keep['CleanupInputRow'],
                                   BoardProofHash=trajectory,
                                   CleanupReason='Identity merge duplicate: same full legal trajectory, players/date/result and compatible rounds; PGN Mentor priority')
                              for row in bucket if row['CleanupInputRow'] != keep['CleanupInputRow'])
    return ('PASS_WITH_RETAINED_RECORDS' if held else 'PASS',
            f'{len(held)} ambiguous/short input records retained; {len(exclusions)} verified copies excluded', exclusions)


def main(work):
    records = b.read(work/'board_inputs.csv')
    sources = b.read(work/'board_sources.csv')
    grouped, raw = defaultdict(list), defaultdict(list)
    memo = {}
    for row in records:
        grouped[row['BoardGroup']].append(row)
    for row in sources:
        key = (row.get('EvidenceVariant', ''), row.get('EvidenceFEN', ''), row.get('EvidenceSetup', ''), row['EvidenceMoves'])
        if key not in memo:
            memo[key] = b.replay(row)
        row['_proof'] = memo[key]
        raw[row['BoardGroup']].append(row)
    decisions, exclusions = [], []
    for group, items in grouped.items():
        status, reason, removed = decide(items, raw[group])
        decisions.append(dict(BoardGroup=group, status=status, reason=reason))
        for row in removed:
            row['BoardGroup'] = group
        exclusions.extend(removed)
    b.write(work/'board_decisions.csv', decisions, ['BoardGroup', 'status', 'reason'])
    b.write(work/'board_exclusions.csv', exclusions, ['BoardGroup', 'CleanupInputRow', 'EvidenceKeptRow', 'BoardProofHash', 'CleanupReason'])
    summary = dict(groups=len(decisions), decisions=dict(Counter(row['status'] for row in decisions)),
                   duplicate_copies_excluded=len(exclusions), ratings_changed=False)
    (work/'board_summary.json').write_text(json.dumps(summary, indent=2), encoding='utf-8')
    print(json.dumps(summary, indent=2))


if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('--work', type=Path, required=True)
    main(parser.parse_args().work)
