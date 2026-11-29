"""Carry inactive ratings for five years before 1900, three years thereafter."""
from bisect import bisect_right
from datetime import date
import json
import importlib.util
from pathlib import Path

ROOT=Path(__file__).resolve().parents[2]
_io_spec=importlib.util.spec_from_file_location('chess_activity_io',Path(__file__).with_name('historical_player_metadata.py'))
_metadata_io=importlib.util.module_from_spec(_io_spec)
_io_spec.loader.exec_module(_metadata_io)

def recent(last,as_of,years=None):
    if years is None:years=5 if as_of.year<1900 else 3
    try:expiry=last.replace(year=last.year+years)
    except ValueError:expiry=last.replace(year=last.year+years,day=28)
    return last<=as_of<expiry

def carry(year,original,histories,players,start=True,history_dates=None):
    # January rankings use completed games before January 1, never a later
    # debut or the pre-game rating from a future event in that year.
    rows=[] if start else [r for r in original if not r.get('carried_forward')]
    present={r['id'] for r in rows}
    as_of=date(year,1,1) if start else date(year,12,31)
    for ident,points in histories.items():
        if ident in present:continue
        dates=history_dates[ident] if history_dates is not None else [p['date'] for p in points]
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
        if start:row.update(era=str(year),season=year,elo=round(point['rating']),tournament='',event='',year_start_snapshot=True)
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
        histories={}
        for ident in players:
            points=json.loads((folder/'history'/(ident+'.json')).read_text(encoding='utf-8'))
            if points:histories[ident]=sorted(points,key=lambda p:p['date'])
        if not histories:continue
        history_dates={ident:[p['date'] for p in points] for ident,points in histories.items()}
        earliest=min(int(points[0]['date'][:4]) for points in histories.values())
        meta_path=folder/'meta.json';meta=json.loads(meta_path.read_text(encoding='utf-8'))
        latest=int((meta.get('asof') or meta['updated_to'])[:4])
        extended=[]
        for year in range(earliest,latest+1):
            extended.extend(carry(year,[],histories,players,history_dates=history_dates))
            path=folder/'snapshots'/(str(year)+'.json')
            snapshot=json.loads(path.read_text(encoding='utf-8')) if path.exists() else {'players':[]}
            records=carry(year,snapshot.get('players',[]),histories,players,start=False,history_dates=history_dates)
            if records:write(path,dict(snapshot,as_of=f'{year}-12-31',players=records))
        combined=sorted(extended,key=lambda r:(-int(r['era']),-r['elo'],r['name']))
        write(era_path,combined);write(folder/'snapshots/era_starts.json',combined)
        years=sorted({int(r['era']) for r in combined},reverse=True)
        write(folder/'snapshots/years.json',years)
        meta_path=folder/'meta.json';meta=json.loads(meta_path.read_text(encoding='utf-8'))
        meta.update(historical_activity_years=5,historical_activity_before_year=1900,activity_years_from_1900=3,year_start_basis='rating held before play on January 1')
        as_of=date.fromisoformat(meta.get('asof') or meta['updated_to'])
        try:cutoff=as_of.replace(year=as_of.year-3)
        except ValueError:cutoff=as_of.replace(year=as_of.year-3,day=28)
        for player in players.values():
            player['active']=date.fromisoformat(player['last_game'])>=cutoff
        write(folder/'players.json',list(players.values()))
        write(meta_path,meta)
        print(folder.name,':',sum(bool(r.get('carried_forward')) for r in extended),'carried-forward ranking entries; five years before 1900, three years from 1900 onwards.',flush=True)

if __name__=='__main__':main()
