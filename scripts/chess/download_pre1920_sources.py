"""Download the three historical collections into isolated staging; resumable."""
from pathlib import Path
from urllib.request import Request,urlopen
from urllib.parse import urljoin,urlsplit,unquote
from html.parser import HTMLParser
import hashlib,json,time,zipfile,io
ROOT=Path(__file__).resolve().parents[2]
OUT=ROOT/'Chess/pipeline_data/imports/pre1920_three_sources'
class Links(HTMLParser):
    def __init__(self):super().__init__();self.links=[]
    def handle_starttag(self,tag,attrs):
        if tag=='a':self.links.append(dict(attrs).get('href',''))
def fetch(url):
    with urlopen(Request(url,headers={'User-Agent':'J-Ratings historical archive comparison/1.0'}),timeout=45) as r:
        data=r.read(150*1024*1024+1)
        if len(data)>150*1024*1024:raise ValueError('Download exceeds 150 MiB')
        return data

def main():
    OUT.mkdir(parents=True,exist_ok=True)
    manifest_path=OUT/'downloads.json'
    manifest=json.loads(manifest_path.read_text(encoding='utf-8')) if manifest_path.exists() else {}
    index='https://www.saund.org.uk/britbase/britpre1920.html'
    cached=OUT/'britbase_index.html'
    if cached.exists():page=cached.read_bytes()
    else:
        page=fetch(index);cached.write_bytes(page)
    parser=Links();parser.feed(page.decode('utf-8',errors='replace'))
    jobs=[('britbase',urljoin(index,h)) for h in parser.links if urlsplit(h).path.lower().endswith(('.pgn','.zip'))]
    jobs+= [('chesscache','https://www.chesscache.com/current%201800-1900.pgn'),('chesscache','https://www.chesscache.com/current%201901-1920.pgn'),('chessnerd','https://pixeldrain.com/api/file/VfsSt1At')]
    jobs=list(dict.fromkeys(jobs));failed=[];blocked=set()
    if any(v.get('source')=='britbase' and ('403' in v.get('error','') or 'Source blocked' in v.get('error','')) for v in manifest.values()):blocked.add('britbase')
    for i,(source,url) in enumerate(jobs,1):
        folder=OUT/source;folder.mkdir(exist_ok=True)
        if source in blocked:
            failed.append(url)
            continue
        name='historical.zip' if source=='chessnerd' else Path(unquote(urlsplit(url).path)).name
        target=folder/name
        try:
            if source in blocked:raise ValueError('Source blocked; skipped remaining requests')
            if target.exists():
                data=target.read_bytes()
                if manifest.get(url,{}).get('sha256')!=hashlib.sha256(data).hexdigest():raise ValueError('Cached checksum mismatch')
            else:
                data=fetch(url)
                if not data.startswith(b'PK') and b'[Event ' not in data:raise ValueError('Response is not a PGN/ZIP')
                temp=target.with_suffix(target.suffix+'.part');temp.write_bytes(data);temp.replace(target)
                time.sleep(1)
            extracted=[]
            if data.startswith(b'PK'):
                with zipfile.ZipFile(io.BytesIO(data)) as z:
                    for member in z.infolist():
                        if member.is_dir() or not member.filename.lower().endswith('.pgn'):continue
                        if member.file_size>500*1024*1024:raise ValueError('PGN exceeds extraction limit')
                        dest=folder/(hashlib.sha256(member.filename.encode()).hexdigest()[:8]+'_'+Path(member.filename).name)
                        if not dest.exists():dest.write_bytes(z.read(member))
                        extracted.append(dest.name)
            manifest[url]=dict(source=source,file=str(target.relative_to(OUT)),bytes=len(data),sha256=hashlib.sha256(data).hexdigest(),extracted=extracted,status='complete')
            print(f'[{i}/{len(jobs)}] {source}: {name} ({len(data):,} bytes)',flush=True)
        except Exception as e:
            
            if getattr(e,'code',None) in (403,429):blocked.add(source)
            failed.append(url);manifest[url]=dict(source=source,status='failed',error=str(e));print(f'FAILED {url}: {e}',flush=True)
        manifest_path.write_text(json.dumps(manifest,indent=2),encoding='utf-8')
    print(f'Downloads: {len(jobs)-len(failed)}/{len(jobs)} complete. Staging: {OUT}',flush=True)
    if failed:raise SystemExit(1)
if __name__=='__main__':main()
