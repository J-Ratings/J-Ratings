"""Download pre-1950 event collections into an isolated, resumable staging folder."""
import argparse
from datetime import datetime, timezone
import hashlib
from html.parser import HTMLParser
import io
import json
from pathlib import Path
import re
import time
from urllib.parse import urljoin, urlsplit, unquote
from urllib.request import Request, urlopen
import zipfile

INDEX='https://www.pgnmentor.com/files.html'
DEFAULT=Path(__file__).resolve().parents[2]/'Chess/pipeline_data/imports/pgnmentor'


class Links(HTMLParser):
    def __init__(self):
        super().__init__();self.links=set()
    def handle_starttag(self,tag,attrs):
        if tag=='a':
            href=dict(attrs).get('href','')
            if href:self.links.add(urljoin(INDEX,href))


def event_urls(html,before=1950):
    parser=Links();parser.feed(html)
    selected=[]
    for url in parser.links:
        p=urlsplit(url)
        if p.scheme!='https' or p.hostname not in ('www.pgnmentor.com','pgnmentor.com'):continue
        if not p.path.startswith('/events/') or not p.path.lower().endswith(('.pgn','.zip')):continue
        filename=unquote(p.path.rsplit('/',1)[-1])
        years=[int(x) for x in re.findall(r'(?<!\d)((?:18|19|20)\d{2})(?!\d)',filename)]
        if years and min(years)>=1800 and max(years)<before:selected.append(url)
    return sorted(selected)


def valid_pgn(data):
    return all(re.search(rb'(?m)^\s*\['+tag+rb'\s+"',data) for tag in (b'Event',b'White',b'Black',b'Result')) and b'<html' not in data[:1024].lower()


def pgn_payload(data):
    if data.startswith(b'PK'):
        with zipfile.ZipFile(io.BytesIO(data)) as z:
            members=[x for x in z.infolist() if x.filename.lower().endswith('.pgn') and not x.is_dir()]
            if len(members)!=1 or members[0].file_size>64*1024*1024:raise ValueError('Expected one PGN of at most 64 MB in archive')
            data=z.read(members[0])
    if not valid_pgn(data):raise ValueError('Response is not a PGN with required game headers')
    return data


def fetch(url):
    last=None
    for attempt in range(3):
        try:
            with urlopen(Request(url,headers={'User-Agent':'J-Ratings historical research downloader/1.0'}),timeout=25) as response:
                final=urlsplit(response.url)
                if final.hostname not in ('www.pgnmentor.com','pgnmentor.com'):raise ValueError('Unexpected download redirect')
                data=response.read(64*1024*1024+1)
                if len(data)>64*1024*1024:raise ValueError('Download exceeds 64 MB')
                return data
        except Exception as e:
            last=e
            if attempt<2:time.sleep(attempt+1)
    raise RuntimeError(str(last))


def main(output=DEFAULT,before=1950,list_only=False):
    output.mkdir(parents=True,exist_ok=True)
    index=fetch(INDEX)
    urls=event_urls(index.decode('utf-8',errors='replace'),before)
    if not urls:raise RuntimeError('No historical event links found; website may have changed')
    (output/'download_index.html').write_bytes(index)
    print(f'Found {len(urls)} event files dated before {before}. Staging only: {output}',flush=True)
    if list_only:
        print('\n'.join(urls));return
    manifest_path=output/'download_manifest.json'
    previous=json.loads(manifest_path.read_text(encoding='utf-8')) if manifest_path.exists() else {}
    records=previous.get('files',{})
    failures=[];downloaded=skipped=0
    def save():
        manifest=dict(source=INDEX,before_year=before,updated_at=datetime.now(timezone.utc).isoformat(),
            files=records,note='Staged downloads only. Public reuse licence not established. No live pipeline inputs changed.')
        temp=manifest_path.with_suffix('.json.part')
        temp.write_text(json.dumps(manifest,indent=2),encoding='utf-8');temp.replace(manifest_path)
    for i,url in enumerate(urls,1):
        filename=Path(unquote(urlsplit(url).path)).stem+'.pgn'
        target=output/filename
        try:
            if target.exists():
                data=target.read_bytes()
                if not valid_pgn(data):raise ValueError('Existing file is invalid; preserved for inspection')
                expected=records.get(url,{}).get('sha256')
                if expected and hashlib.sha256(data).hexdigest()!=expected:raise ValueError('Existing file checksum changed; preserved for inspection')
                status='already_present';skipped+=1
            else:
                data=pgn_payload(fetch(url))
                temp=target.with_suffix('.pgn.part');temp.write_bytes(data);temp.replace(target)
                status='downloaded';downloaded+=1
                time.sleep(.2)
            records[url]=dict(file=filename,status=status,bytes=len(data),sha256=hashlib.sha256(data).hexdigest(),
                game_headers=len(re.findall(rb'(?m)^\s*\[Event\s+"',data)))
            print(f'[{i}/{len(urls)}] {status}: {filename}',flush=True)
        except Exception as e:
            failures.append(filename)
            records[url]=dict(file=filename,status='failed',error=str(e))
            print(f'[{i}/{len(urls)}] FAILED: {filename}: {e}',flush=True)
        save()
    print(f'Finished: {downloaded} downloaded, {skipped} already present, {len(failures)} failed.',flush=True)
    print('Rerun the same command to resume. No ratings calculated or game files added to source.',flush=True)
    if failures:raise RuntimeError('Some downloads failed; successful files are saved. See download_manifest.json')


if __name__=='__main__':
    parser=argparse.ArgumentParser()
    parser.add_argument('--output',type=Path,default=DEFAULT)
    parser.add_argument('--before',type=int,default=1950)
    parser.add_argument('--list-only',action='store_true')
    args=parser.parse_args();main(args.output,args.before,args.list_only)
