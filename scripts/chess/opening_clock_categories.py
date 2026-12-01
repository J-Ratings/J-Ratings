"""Cache conservative first-five-full-move clock evidence. Source PGNs unchanged."""
from pathlib import Path
import argparse,csv,hashlib,io,json,re,time
import chess,chess.pgn
ROOT=Path(__file__).resolve().parents[2];BASE=ROOT/'Chess/pipeline_data'
OUT=BASE/'cache/opening_clocks';VERSION='opening_clocks_five_moves_v1'
TAG=re.compile(rb'^\[(\w+)\s+"(.*)"\]\s*$')
CLK=re.compile(r'\[%clk\s+(\d+):([0-5]\d):([0-5]\d(?:\.\d+)?)\s*\]')
class OpeningDone(Exception):pass
class OpeningVisitor(chess.pgn.BaseVisitor):
    def __init__(self):self.clocks={};self.ply=0;self.bad=False
    def begin_variation(self):return chess.pgn.SKIP
    def visit_move(self,board,move):
        self.ply+=1
        if self.ply>10:raise OpeningDone()
    def visit_comment(self,comment):
        if 1<=self.ply<=10:
            matches=CLK.findall(comment)
            if len(matches)==1 and self.ply not in self.clocks:
                h,m,s=matches[0];self.clocks[self.ply]=int(h)*3600+int(m)*60+float(s)
            elif '%clk' in comment:self.bad=True
    def handle_error(self,error):self.bad=True
    def result(self):return self

def classify(headers,movetext):
    if headers.get('FEN') or headers.get('SetUp')=='1':return '',[]
    if headers.get('Variant','').lower() not in ('','standard','chess'):return '',[]
    # Never reinterpret late clock annotations as opening clocks.
    if not re.match(r'\s*(?:\{[^}]*\}\s*)*1\.(?!\.)',movetext):return '',[]
    visitor=OpeningVisitor()
    try:chess.pgn.read_game(io.StringIO(movetext),Visitor=lambda:visitor)
    except OpeningDone:pass
    except (ValueError,IndexError):return '',[]
    values=[visitor.clocks.get(i) for i in range(1,11)]
    if visitor.bad or any(v is None for v in values):return '',values
    def band(v):
        if 120<=v<600:return 'Blitz'
        if 600<=v<=1800:return 'Rapid'
        if v>1800:return 'Classical'
        return ''
    bands={band(v) for v in values}
    return (next(iter(bands)) if len(bands)==1 else ''),values

def records(path):
    headers={};prefix=bytearray();number=0;has_moves=False
    with path.open('rb') as f:
        for line in f:
            m=TAG.match(line.strip()) if line.startswith(b'[') else None
            if m:
                if m[1]==b'Event':
                    if headers:yield number,headers,bytes(prefix)
                    number+=1;headers={};prefix=bytearray();has_moves=False
                headers[m[1].decode('ascii')]=m[2].decode('utf-8',errors='replace')
            elif headers and len(prefix)<32768:
                prefix.extend(line[:32768-len(prefix)])
        if headers:yield number,headers,bytes(prefix)

def signature(path):return {'bytes':path.stat().st_size,'mtime':path.stat().st_mtime}
def main(only=None):
    OUT.mkdir(parents=True,exist_ok=True);started=time.monotonic()
    receipt=OUT/'manifest.json';old=json.loads(receipt.read_text(encoding='utf-8')) if receipt.exists() else {}
    code=hashlib.sha256(Path(__file__).read_bytes()).hexdigest();files=sorted((BASE/'source').glob('*.pgn'))
    if only:files=[p for p in files if p.name in only]
    manifest=old if old.get('code')==code else {'version':VERSION,'code':code,'files':{}}
    for i,path in enumerate(files,1):
        target=OUT/(path.stem+'.csv');sig=signature(path);entry=manifest['files'].get(path.name,{})
        if entry.get('source')==sig and target.exists() and entry.get('sha256')==hashlib.sha256(target.read_bytes()).hexdigest() and (OUT/(path.stem+'.rounds.csv')).exists() and entry.get('rounds_sha256')==hashlib.sha256((OUT/(path.stem+'.rounds.csv')).read_bytes()).hexdigest():
            print(f'[{i}/{len(files)}] cached: {path.name}',flush=True);continue
        groups={};counts={};total=0;last=time.monotonic()
        round_target=OUT/(path.stem+'.rounds.csv');round_temp=round_target.with_suffix('.csv.part')
        round_stream=round_temp.open('w',encoding='utf-8-sig',newline='')
        round_fields=['SourceFile','Event','Date','UTCDate','StudyName','White','Black','Result','Round']
        round_writer=csv.DictWriter(round_stream,fieldnames=round_fields);round_writer.writeheader()
        for n,h,prefix in records(path):
            total+=1
            round_value=h.get('Round','').strip()
            # Prefer a clearly numbered broadcast round over chapter numbering.
            url_round=re.search(r'/round-(\d+)(?:[-/])',h.get('BroadcastURL',''))
            if url_round:round_value=url_round[1]
            if re.fullmatch(r'[1-9]\d{0,2}(?:\.[1-9]\d*)?',round_value):
                round_row={k:h.get(k,'') for k in round_fields};round_row.update(SourceFile=path.name,Round=round_value.split('.')[0]);round_writer.writerow(round_row)
            # Count indistinguishable raw-header contexts, including missing clocks.
            key_values=[h.get(k,'') for k in ('Event','Date','UTCDate','StudyName','White','Black','Result')]
            key=hashlib.blake2b(json.dumps(key_values).encode(),digest_size=16).digest()
            counts[key]=counts.get(key,0)+1
            if b'%clk' in prefix:
                category,values=classify(h,prefix.decode('utf-8',errors='replace'))
                if key not in groups:groups[key]={'headers':h,'categories':set(),'clocked':0,'first_game':n,'values':values}
                g=groups[key];g['categories'].add(category);g['clocked']+=1
            if time.monotonic()-last>15:
                print(f'  {path.name}: {total:,} games scanned; elapsed {time.monotonic()-started:.1f}s',flush=True);last=time.monotonic()
        round_stream.close()
        rows=[]
        for key,g in groups.items():
            h=g['headers'];category=next(iter(g['categories'])) if len(g['categories'])==1 and g['clocked']==counts[key] else ''
            row={k:h.get(k,'') for k in ('Event','Date','UTCDate','StudyName','White','Black','Result')}
            row.update(SourceFile=path.name,ClockCategory=category,SourceRecords=counts[key],SourceGame=g['first_game'],OpeningSeconds=json.dumps(g['values']))
            rows.append(row)
        fields=['SourceFile','Event','Date','UTCDate','StudyName','White','Black','Result','ClockCategory','SourceRecords','SourceGame','OpeningSeconds']
        temp=target.with_suffix('.csv.part')
        with temp.open('w',encoding='utf-8-sig',newline='') as f:
            w=csv.DictWriter(f,fieldnames=fields);w.writeheader();w.writerows(rows)
        if signature(path)!=sig:raise RuntimeError('Source changed during clock scan: '+path.name)
        temp.replace(target);round_temp.replace(round_target)
        manifest['files'][path.name]={'source':sig,'sha256':hashlib.sha256(target.read_bytes()).hexdigest(),'rounds_sha256':hashlib.sha256(round_target.read_bytes()).hexdigest(),'games':total,'clock_contexts':len(rows),'conclusive':sum(bool(r['ClockCategory']) for r in rows)}
        receipt.write_text(json.dumps(manifest,indent=2),encoding='utf-8')
        print(f'[{i}/{len(files)}] {path.name}: {sum(bool(r["ClockCategory"]) for r in rows):,} conclusive clock contexts; elapsed {time.monotonic()-started:.1f}s',flush=True)
    print(f'CLOCK SCAN COMPLETE: {time.monotonic()-started:.1f}s. Source PGNs and ratings unchanged.',flush=True)
if __name__=='__main__':
    parser=argparse.ArgumentParser();parser.add_argument('--source',action='append');args=parser.parse_args();main(args.source)
