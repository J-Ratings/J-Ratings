"""Read targeted source events for identity validation. No aliases/ratings change."""
import csv
import argparse
import hashlib
import json
from pathlib import Path
import re
import time

ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT / 'Chess/pipeline_data'
WORK = BASE / 'rebuilds/full_two_pass_identities_v1'
OUT = WORK / 'source_audit'
FIELDS = ['source_file', 'source_game_number', 'Event', 'Date', 'UTCDate', 'Round',
          'White', 'Black', 'WhiteFideId', 'BlackFideId', 'WhiteElo', 'BlackElo',
          'Result', 'Site', 'StudyName', 'Variant', 'FEN', 'SetUp',
          'mainline_plies', 'mainline_sha256', 'movetext_sha256', 'mainline_tokens']
TAG = re.compile(r'^\[(\w+)\s+"(.*)"\]$')


def mainline(moves):
    # Strip comments and nested variations without interpreting chess moves.
    # Hashes corroborate records; they never authorize automatic deletion.
    result = []; brace = 0; variation = 0; semicolon = False
    for char in moves:
        if semicolon:
            if char in '\r\n':
                semicolon = False
                result.append(' ')
            continue
        if brace:
            if char == '}':
                brace -= 1
                result.append(' ')
            elif char == '{':
                brace += 1
            continue
        if char == '{':
            brace += 1
            result.append(' ')
        elif char == ';':
            semicolon = True
        elif char == '(':
            variation += 1
            result.append(' ')
        elif char == ')':
            variation = max(0, variation - 1)
            result.append(' ')
        elif not variation:
            result.append(char)
    text = re.sub(r'\$\d+', ' ', ''.join(result))
    text = re.sub(r'\b\d+\.(?:\.\.)?', ' ', text)
    tokens = [re.sub(r'[!?+#]+$', '', t).replace('0-0-0', 'O-O-O').replace('0-0', 'O-O') for t in text.split()
              if t not in ('1-0', '0-1', '1/2-1/2', '*', '...', 'e.p.', 'ep')]
    return tokens


def records(path, events):
    headers = {}; moves = []; number = 0

    def record():
        if headers.get('Event') not in events:
            return None
        raw = '\n'.join(moves)
        tokens = mainline(raw)
        row = {field: headers.get(field, '') for field in FIELDS}
        row.update(source_file=path.name, source_game_number=number,
                   mainline_plies=len(tokens),
                   mainline_tokens=' '.join(tokens),
                   mainline_sha256=hashlib.sha256(' '.join(tokens).encode()).hexdigest() if len(tokens) >= 4 else '',
                   movetext_sha256=hashlib.sha256(' '.join(raw.split()).encode()).hexdigest())
        return row

    with path.open(encoding='utf-8-sig', errors='replace') as stream:
        for line in stream:
            match = TAG.match(line.strip())
            if match and match[1] == 'Event':
                if headers:
                    row = record()
                    if row is not None:
                        yield row
                headers = {}; moves = []; number += 1
                if number % 200000 == 0:
                    print(f'  {path.name}: {number:,} source games scanned', flush=True)
            if match:
                headers.setdefault(match[1], match[2])
            elif headers.get('Event') in events:
                moves.append(line)
        if headers:
            row = record()
            if row is not None:
                yield row


def main(validation=None, output=None):
    validation = validation or WORK / 'validation'
    output = output or OUT
    targets = {}
    for filename, column in [('self_opponents.csv', 'SourceFile'), ('introduced_duplicate_candidates.csv', 'sources')]:
        with (validation / filename).open(encoding='utf-8-sig', newline='') as stream:
            for row in csv.DictReader(stream):
                for source in row[column].split('; '):
                    if Path(source).name != source:
                        raise ValueError('Expected a PGN basename, not a path')
                    targets.setdefault(source, set()).add(row['Event'])
    output.mkdir(parents=True, exist_ok=True)
    receipt_path = output / 'scan_receipt.json'
    old = json.loads(receipt_path.read_text()) if receipt_path.exists() else {}
    code_hash = hashlib.sha256(Path(__file__).read_bytes()).hexdigest()
    summary = {}
    started = time.monotonic()
    for source, events in sorted(targets.items()):
        path = BASE / 'source' / source
        info = path.stat()
        signature = {'bytes': info.st_size, 'mtime_ns': info.st_mtime_ns,
                     'events': sorted(events), 'code_sha256': code_hash}
        destination = output / (Path(source).stem + '.csv')
        if old.get(source, {}).get('signature') == signature and destination.exists():
            print(f'Reusing completed source audit: {source}', flush=True)
            summary[source] = old[source]['records']
            continue
        print(f'Scanning {source}: {len(events)} targeted events (all dates retained)', flush=True)
        count = 0
        temporary = destination.with_suffix('.csv.tmp')
        with temporary.open('w', encoding='utf-8-sig', newline='') as stream:
            writer = csv.DictWriter(stream, fieldnames=FIELDS)
            writer.writeheader()
            for row in records(path, events):
                writer.writerow(row)
                count += 1
        temporary.replace(destination)
        old[source] = {'signature': signature, 'records': count}
        receipt_path.write_text(json.dumps(old, indent=2), encoding='utf-8')
        summary[source] = count
        print(f'  Saved {count:,} matching raw records.', flush=True)
    (output / 'summary.json').write_text(json.dumps({'source_records': summary,
        'elapsed_seconds': round(time.monotonic() - started, 1),
        'ratings_changed': False, 'records_deleted': 0}, indent=2), encoding='utf-8')
    print(f'SOURCE AUDIT COMPLETE. Reports: {output}')
    print('No aliases, source files, ratings or website data were modified.')


if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('--validation-dir', type=Path)
    parser.add_argument('--output', type=Path)
    args = parser.parse_args()
    main(args.validation_dir, args.output)
