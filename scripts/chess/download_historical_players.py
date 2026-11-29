"""Download complete career collections for historical players, without date filtering."""
import argparse
from datetime import datetime,timezone
import hashlib
import html
import importlib.util
import json
from pathlib import Path
import re
import time
from urllib.error import HTTPError

ROOT=Path(__file__).resolve().parents[2]
spec=importlib.util.spec_from_file_location('downloads',ROOT/'scripts/chess/download_pgnmentor.py')
d=importlib.util.module_from_spec(spec);spec.loader.exec_module(d)
OUTPUT=d.DEFAULT/'player_collections'
# Historical players in PGN Mentor's dedicated catalogue. This selects files,
# not player identities: names inside each PGN still go through import matching.
HISTORICAL=set('Anderssen Bird Blackburne Chigorin DeLaBourdonnais Gunsberg Horwitz Janowski Lasker MacKenzie Maroczy Marshall McDonnell Morphy Paulsen Philidor Pillsbury Schlechter Staunton Steinitz Tarrasch Teichmann Winawer Zukertort'.split())

def collections(page):
    found={}
    for row in re.findall(r'<tr\b[^>]*>(.*?)</tr>',page,re.I|re.S):
        match=re.search(r'href=["\x27](players/([^/"\x27]+)\.(?:zip|pgn))["\x27]',row,re.I)
        if match and match[2] in HISTORICAL:
            text=html.unescape(re.sub('<[^>]+>',' ',row))
            count=re.search(r'([\d,]+)\s+games',text)
            found[match[2]]=dict(collection=match[2],url=d.urljoin(d.INDEX,match[1]),
                listed_games=int(count[1].replace(',','')) if count else None)
    return [found[k] for k in sorted(found)]

def split_games(data):
    text=data.decode('utf-8-sig',errors='replace')
    return [x for x in re.split(r'(?m)(?=^[ \t]*\[Event\s+")',text) if re.search(r'^\s*\[Event\s+"',x)]

def filter_historical(data):
    kept=[];later=unknown=0
    for game in split_games(data):
        match=re.search(r'(?m)^\s*\[Date\s+"(\d{4})\.',game)
        if not match:unknown+=1
        elif int(match[1])<1900:kept.append(game.rstrip()+'\n\n')
        else:later+=1
    return ''.join(kept).encode('utf-8'),len(kept),later,unknown

def fetch(url):
    # Two retries for transient network failures. Never retry access/rate limits.
    from urllib.request import Request,urlopen
    for attempt in range(3):
        try:
            with urlopen(Request(url,headers={'User-Agent':'J-Ratings historical research downloader/1.0'}),timeout=25) as response:
                if d.urlsplit(response.url).hostname not in ('www.pgnmentor.com','pgnmentor.com'):raise ValueError('Unexpected redirect')
                data=response.read(64*1024*1024+1)
                if len(data)>64*1024*1024:raise ValueError('File exceeds size limit')
                return data
        except HTTPError as e:
            if e.code in (403,429) or attempt==2:raise
        except OSError:
            if attempt==2:raise
        time.sleep(2*(attempt+1))

def main(plan_only=False):
    cached=d.DEFAULT/'download_index.html'
    page=cached.read_text(encoding='utf-8') if plan_only and cached.exists() else fetch(d.INDEX).decode('utf-8',errors='replace')
    selected=collections(page)
    if not selected:raise ValueError('No historical player downloads found')
    print(f'{len(selected)} historical player collections; {sum(x["listed_games"] or 0 for x in selected):,} listed whole-career games. Keeping complete careers.',flush=True)
    print(', '.join(x['collection'] for x in selected),flush=True)
    if plan_only:return
    OUTPUT.mkdir(parents=True,exist_ok=True)
    raw=OUTPUT/'raw';raw.mkdir(exist_ok=True)
    manifest_path=OUTPUT/'download_manifest.json'
    manifest=json.loads(manifest_path.read_text(encoding='utf-8')) if manifest_path.exists() else dict(files={})
    failures=[]
    for i,entry in enumerate(selected,1):
        name=entry['collection'];path=raw/(name+'.pgn')
        try:
            if path.exists():
                data=path.read_bytes()
                if not d.valid_pgn(data):raise ValueError('Existing file invalid; preserved')
                previous=manifest['files'].get(name,{})
                if previous.get('sha256') and hashlib.sha256(data).hexdigest()!=previous['sha256']:raise ValueError('Existing checksum changed; preserved')
            else:
                time.sleep(2)
                data=d.pgn_payload(fetch(entry['url']))
                temp=path.with_suffix('.pgn.part');temp.write_bytes(data);temp.replace(path)
            count=len(split_games(data))
            manifest['files'][name]=dict(entry,sha256=hashlib.sha256(data).hexdigest(),
                games=count,date_filter_applied=False,status='complete')
            print(f'[{i}/{len(selected)}] {name}: {count} games; complete collection saved.',flush=True)
        except Exception as e:
            failures.append(name);manifest['files'][name]=dict(entry,status='failed',error=str(e))
            print(f'[{i}/{len(selected)}] FAILED {name}: {e}',flush=True)
            if isinstance(e,HTTPError) and e.code in (403,429):
                print('Stopping: website denied access or requested a slower rate.',flush=True)
                manifest_path.write_text(json.dumps(manifest,indent=2),encoding='utf-8');raise
        manifest['updated_at']=datetime.now(timezone.utc).isoformat()
        manifest_path.write_text(json.dumps(manifest,indent=2),encoding='utf-8')
    print('Complete collection records:',sum(x.get('games',0) for x in manifest['files'].values()),flush=True)
    print('Saved to:',raw,flush=True)
    print('No games imported or ratings changed. Rerun to resume completed downloads.',flush=True)
    if failures:raise RuntimeError('Downloads failed: '+', '.join(failures))

if __name__=='__main__':
    parser=argparse.ArgumentParser();parser.add_argument('--plan-only',action='store_true')
    main(parser.parse_args().plan_only)
