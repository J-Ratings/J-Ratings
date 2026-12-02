"""Stream cached speed evidence into a small actionable index; never rescan PGNs."""
import argparse,csv,hashlib,json
from pathlib import Path

def compact(source):
    source=Path(source);target=source.with_suffix('.speed.csv');receipt=target.with_suffix('.json')
    original=json.loads(source.with_suffix('.json').read_text(encoding='utf-8'))
    stamp=dict(input_sha256=original['sha256'],size=source.stat().st_size,
               mtime=source.stat().st_mtime,code=hashlib.sha256(Path(__file__).read_bytes()).hexdigest())
    if target.exists() and receipt.exists() and json.loads(receipt.read_text())==stamp:
        return
    temp=target.with_suffix('.csv.part');kept=0
    with source.open(encoding='utf-8-sig',newline='') as incoming,temp.open('w',encoding='utf-8-sig',newline='') as outgoing:
        reader=csv.DictReader(incoming);writer=csv.DictWriter(outgoing,fieldnames=reader.fieldnames);writer.writeheader()
        for row in reader:
            if any(row[k] for k in ('TimeControlCategory','ClockCategory','ExcludedReason')):
                writer.writerow(row);kept+=1
    temp.replace(target);receipt.write_text(json.dumps(stamp),encoding='utf-8')
    print(f'[SPEED INDEX] {source.name}: {kept:,} actionable records; PGN not rescanned.',flush=True)

if __name__=='__main__':
    p=argparse.ArgumentParser();p.add_argument('source');compact(p.parse_args().source)
