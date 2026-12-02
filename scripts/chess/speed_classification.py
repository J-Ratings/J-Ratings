"""Per-source-record speed evidence. Never combine different games' clocks."""
from pathlib import Path
import argparse, csv, hashlib, json, re
from opening_clock_categories import records, classify, signature

ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT / 'Chess/pipeline_data'
VERSION = 'per_game_speed_v1'

def time_control_category(value):
    """PGN seconds, optionally staged or with increment; use the initial time."""
    value = (value or '').strip()
    stage = r'(?:[1-9]\d*/)?\d+(?:\+\d+)?'
    if not re.fullmatch(stage + r'(?::' + stage + r')*', value):
        return ''
    initial = value.split(':')[0].split('/')[-1]
    seconds = int(initial.split('+')[0])
    if seconds == 0 and ('+' not in initial or int(initial.split('+')[1]) == 0):
        return ''
    return 'Blitz' if seconds < 600 else 'Rapid' if seconds <= 1800 else 'Classical'

def evidence(headers, moves):
    excluded = ''
    if headers.get('Termination', '').strip().lower() == 'unplayed':
        excluded = 'Explicit PGN Termination: Unplayed'
    elif re.search(r'armageddon|\bodds\b|\bhandicap\b', ' '.join(headers.get(k, '') for k in ('Event','StudyName','BroadcastURL','GameURL')), re.I):
        excluded = 'Armageddon/odds/handicap'
    tc = time_control_category(headers.get('TimeControl'))
    clock = classify(headers, moves)[0] if not tc and not excluded and '%clk' in moves else ''
    return tc, clock, excluded

def scan(filename):
    if Path(filename).name != filename or not filename.endswith('.pgn'):
        raise ValueError('Expected a source PGN filename')
    source = BASE / 'source' / filename
    folder = BASE / 'cache/per_game_speed'; folder.mkdir(parents=True, exist_ok=True)
    target = folder / (source.stem + '.csv'); receipt = target.with_suffix('.json')
    stamp = dict(version=VERSION, source=signature(source), code=hashlib.sha256(Path(__file__).read_bytes() + (ROOT/'scripts/chess/opening_clock_categories.py').read_bytes()).hexdigest())
    if target.exists() and receipt.exists():
        previous = json.loads(receipt.read_text())
        if all(previous.get(k) == v for k,v in stamp.items()) and previous.get('sha256') == hashlib.sha256(target.read_bytes()).hexdigest():
            print('Speed evidence cached:', filename, flush=True); return
    temp = target.with_suffix('.csv.part')
    with temp.open('w', encoding='utf-8-sig', newline='') as stream:
        fields = ['SourceRecord','Event','StudyName','DateRaw','BroadcastURL','TimeControl','White','Black','Result','TimeControlCategory','ClockCategory','ExcludedReason','GameURL','Round']
        writer = csv.DictWriter(stream, fieldnames=fields); writer.writeheader()
        count = 0
        for number, headers, prefix in records(source):
            tc, clock, excluded = evidence(headers, prefix.decode('utf-8', errors='replace'))
            row = {k: headers.get(k, '') for k in ('Event','StudyName','BroadcastURL','TimeControl','White','Black','Result','GameURL','Round')}
            row['DateRaw'] = headers.get('Date') or headers.get('UTCDate','')
            row.update(SourceRecord=number,TimeControlCategory=tc,ClockCategory=clock,ExcludedReason=excluded)
            writer.writerow(row); count += 1
    if signature(source) != stamp['source']: raise RuntimeError('Source changed during speed scan')
    temp.replace(target)
    stamp['sha256'] = hashlib.sha256(target.read_bytes()).hexdigest()
    receipt.write_text(json.dumps(stamp),encoding='utf-8')
    print(f'Speed evidence: {filename}: {count:,} individual records',flush=True)

if __name__ == '__main__':
    parser = argparse.ArgumentParser(); parser.add_argument('--source',action='append',required=True)
    for filename in parser.parse_args().source: scan(filename)
