"""Drop redundant, unused export columns; retain every game and rating point.

Website JSON is a delivery format, not a pipeline checkpoint. Raw source and
rating outputs remain local and unchanged.
"""
import json
from pathlib import Path
from historical_player_metadata import write_text, write_bytes

ROOT=Path(__file__).resolve().parents[2]


def ignore_orphan_exports():
    patterns=[]
    for pool in ('classical','rapid','blitz','freestyle'):
        folder=ROOT/'Chess/data'/pool
        ids={str(r['id']) for r in json.loads((folder/'players.json').read_text(encoding='utf-8'))}
        ids.update(str(r['id']) for r in json.loads((folder/'era_starts.json').read_text(encoding='utf-8')))
        for kind in ('games','history'):
            patterns.extend('/'+f.relative_to(ROOT/'Chess/data').as_posix() for f in (folder/kind).glob('*.json') if f.stem not in ids)
    write_text(ROOT/'Chess/data/.gitignore','# Generated: obsolete profile IDs retained locally, not used by website.\n'+'\n'.join(sorted(patterns))+'\n')
    print(f'Ignored {len(patterns)} obsolete per-profile exports; no local files deleted.')


def compact_row(row,kind):
    result=dict(row)
    for key in (('seq','era','season','new') if kind=='games' else ('era','season')):
        result.pop(key,None)
    if result.get('tournament')==result.get('event'):result.pop('tournament',None)
    return result


def main():
    before=after=count=0
    for pool in ('classical','rapid','blitz','freestyle'):
        for kind in ('games','history'):
            print(f'Compacting {pool}/{kind}...',flush=True)
            for file in (ROOT/'Chess/data'/pool/kind).glob('*.json'):
                raw=file.read_bytes();rows=json.loads(raw)
                if not isinstance(rows,list):raise ValueError(f'Expected row list: {file}')
                output=json.dumps([compact_row(r,kind) for r in rows],ensure_ascii=False,separators=(',',':')).encode('utf-8')
                before+=len(raw);after+=len(output);count+=1
                if raw!=output:write_bytes(file,output)
    print(f'Website histories/games: {count} files; {before/1024**2:.1f} -> {after/1024**2:.1f} MiB. No games or rating points removed.')
    ignore_orphan_exports()


if __name__=='__main__':main()
