"""Carry ratings into pre-1900 ranking years for five years after last play."""
from bisect import bisect_right
from datetime import date
import json
import importlib.util
from pathlib import Path

ROOT=Path(__file__).resolve().parents[2]
_io_spec=importlib.util.spec_from_file_location('chess_activity_io',Path(__file__).with_name('historical_player_metadata.py'))
_metadata_io=importlib.util.module_from_spec(_io_spec)
_io_spec.loader.exec_module(_metadata_io)

def recent(last,as_of):
    try:expiry=last.replace(year=last.year+5)
    except ValueError:expiry=last.replace(year=last.year+5,day=28)
    return last<=as_of<expiry

def carry(year,original,histories,players,start=True):
    rows=[r for r in original if not r.get('carried_forward')]
    present={r['id'] for r in rows}
    as_of=date(year,1,1) if start else date(year,12,31)
    for ident,points in histories.items():
        if ident in present:continue
        dates=[p['date'] for p in points]
        pos=bisect_right(dates,as_of.isoformat())-1
        # At the start of a year, use completed games strictly before Jan 1.
        if start:
            while pos>=0 and dates[pos]>=as_of.isoformat():pos-=1
        if pos<0:continue
        last=date.fromisoformat(dates[pos])
        if not recent(last,as_of):continue
        point=points[pos];p=players[ident]
        row={k:p.get(k,'') for k in ('id','name','fide_id','federation','flag','gender')}
        row.update(carried_forward=True,last_game=last.isoformat())
        if start:row.update(era=str(year),season=year,elo=round(point['rating']),tournament='',event='')
        else:row.update(rating=round(point['rating']),active=True)
        rows.append(row)
    return sorted(rows,key=lambda r:(-r.get('elo',r.get('rating',0)),r['name']))

def write(path,value):
    _metadata_io.write(path,value)

def main():
    for folder in (ROOT/'Chess/data').iterdir():
        era_path=folder/'era_starts.json'
        if not folder.is_dir() or not era_path.exists():continue
        eras=json.loads(era_path.read_text(encoding='utf-8'))
        players=json.loads((folder/'players.json').read_text(encoding='utf-8'))
        if isinstance(players,dict):players=players['players']
        players={p['id']:p for p in players}
        original=[r for r in eras if not r.get('carried_forward')]
        early=[r for r in original if int(r['era'])<1900 and r['id'] in players]
        if not early:continue
        histories={}
        for ident in {r['id'] for r in early}:
            points=json.loads((folder/'history'/(ident+'.json')).read_text(encoding='utf-8'))
            histories[ident]=sorted([p for p in points if p['date']<'1900-01-01'],key=lambda p:p['date'])
        earliest=min(int(r['era']) for r in early)
        later=[r for r in original if int(r['era'])>=1900]
        extended=[]
        for year in range(earliest,1900):
            extended.extend(carry(year,[r for r in early if int(r['era'])==year],histories,players))
            path=folder/'snapshots'/(str(year)+'.json')
            snapshot=json.loads(path.read_text(encoding='utf-8')) if path.exists() else {'players':[]}
            records=carry(year,snapshot.get('players',[]),histories,players,start=False)
            if records:write(path,dict(snapshot,as_of=f'{year}-12-31',players=records))
        combined=sorted(later+extended,key=lambda r:(-int(r['era']),-r['elo'],r['name']))
        write(era_path,combined);write(folder/'snapshots/era_starts.json',combined)
        years=sorted({int(r['era']) for r in combined},reverse=True)
        write(folder/'snapshots/years.json',years)
        meta_path=folder/'meta.json';meta=json.loads(meta_path.read_text(encoding='utf-8'))
        meta.update(historical_activity_years=5,historical_activity_before_year=1900)
        write(meta_path,meta)
        print(folder.name,':',sum(bool(r.get('carried_forward')) for r in extended),'carried-forward pre-1900 ranking entries; five-year activity window.')

if __name__=='__main__':main()
