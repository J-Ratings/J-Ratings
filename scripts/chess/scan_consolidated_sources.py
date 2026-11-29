"""Resumable targeted source evidence for merged-profile duplicate checks."""
import argparse
from collections import defaultdict
import csv
import hashlib
import importlib.util
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT/'Chess/pipeline_data'
spec = importlib.util.spec_from_file_location('scanner', Path(__file__).with_name('09_audit_flagged_pgns.py'))
s = importlib.util.module_from_spec(spec)
spec.loader.exec_module(s)


def main(work):
    target_path = work/'source_targets.csv'
    policy = json.loads((work/'identity_policy.json').read_text(encoding='utf-8'))
    imports = defaultdict(list)
    for name in policy.get('import_inputs', []):
        path = BASE/name
        imports['pgnmentor__'+path.name].append(path)
    targets = defaultdict(set)
    with target_path.open(encoding='utf-8-sig', newline='') as stream:
        for row in csv.DictReader(stream):
            targets[row['SourceFile']].add(row['Event'])
    output = work/'source_evidence'
    output.mkdir(exist_ok=True)
    for label, events in sorted(targets.items()):
        if Path(label).name != label:
            raise ValueError('Invalid source label')
        if label.startswith('pgnmentor__'):
            candidates = imports[label]
            if len(candidates) != 1:
                raise ValueError('Missing/ambiguous frozen import path: '+label)
            path = candidates[0]
        else:
            path = BASE/'source'/label
        info = path.stat()
        receipt = dict(file=str(path.relative_to(BASE)), bytes=info.st_size, mtime_ns=info.st_mtime_ns,
                       events=sorted(events), scanner_sha256=hashlib.sha256(Path(s.__file__).read_bytes()).hexdigest())
        key = hashlib.sha256(label.encode()).hexdigest()[:16]
        saved, marker = output/(key+'.csv'), output/(key+'.json')
        if saved.exists() and marker.exists() and json.loads(marker.read_text()) == receipt:
            print('Reusing source evidence: '+label, flush=True)
            continue
        print(f'Scanning {label}: {len(events)} targeted events', flush=True)
        temp = saved.with_suffix('.csv.part')
        count = 0
        with temp.open('w', encoding='utf-8-sig', newline='') as stream:
            writer = csv.DictWriter(stream, fieldnames=s.FIELDS)
            writer.writeheader()
            for row in s.records(path, events):
                row['source_file'] = label
                writer.writerow(row)
                count += 1
        after = path.stat()
        if (after.st_size, after.st_mtime_ns) != (info.st_size, info.st_mtime_ns):
            raise RuntimeError('Source changed during scan')
        temp.replace(saved)
        marker.write_text(json.dumps(receipt), encoding='utf-8')
        print(f'Saved {count:,} source records.', flush=True)


if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('--work', type=Path, required=True)
    main(parser.parse_args().work)
