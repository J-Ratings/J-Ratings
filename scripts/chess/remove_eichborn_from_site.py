"""Remove an excluded player's published records; Elo corrections need rebuild."""
from datetime import datetime,timezone
import json
from pathlib import Path
import re
import shutil

ROOT=Path(__file__).resolve().parents[2]
def excluded(name):
    return re.sub('[^a-z]','',name.lower()) in ('eichbornlouis','louiseichborn')

def main():
    backup=ROOT/'Chess/pipeline_data/imports/excluded_player_site_backup'/datetime.now(timezone.utc).strftime('%Y%m%d_%H%M%S')
    changed=0
    def preserve(path):
        target=backup/path.relative_to(ROOT);target.parent.mkdir(parents=True,exist_ok=True);shutil.copy2(path,target)
    for folder in (ROOT/'Chess/data').iterdir():
        players_file=folder/'players.json'
        if not folder.is_dir() or not players_file.exists():continue
        data=json.loads(players_file.read_text(encoding='utf-8'))
        players=data if isinstance(data,list) else data.get('players',[])
        ids={p['id'] for p in players if excluded(p['name'])}
        opponents=set()
        for ident in ids:
            games=folder/'games'/(ident+'.json')
            if games.exists():
                for row in json.loads(games.read_text(encoding='utf-8')):
                    opponents.update(n for n in (row.get('white',''),row.get('black','')) if n and not excluded(n))
        opponent_ids={p['id'] for p in players if p['name'] in opponents}
        files=[players_file,folder/'era_starts.json',*list((folder/'snapshots').glob('*.json'))]
        files += [folder/'games'/(ident+'.json') for ident in opponent_ids]
        for path in files:
            if not path.exists():continue
            payload=json.loads(path.read_text(encoding='utf-8'))
            records=payload if isinstance(payload,list) else payload.get('players',[])
            if not isinstance(records,list):continue
            kept=[x for x in records if not isinstance(x,dict) or not (excluded(x.get('name','')) or x.get('id') in ids or excluded(x.get('white','')) or excluded(x.get('black','')))]
            if len(kept)==len(records):continue
            preserve(path)
            if isinstance(payload,list):payload=kept
            else:payload['players']=kept
            path.write_text(json.dumps(payload,ensure_ascii=False,separators=(',',':')),encoding='utf-8');changed+=1
        for ident in ids:
            for sub in ('history','games'):
                path=folder/sub/(ident+'.json')
                if path.exists():preserve(path);path.unlink();changed+=1
    print(f'Removed Eichborn from website records; {changed} files changed. Backup: {backup}')
    print('Stored Elo values are unchanged until the exclusion rebuild runs.')

if __name__=='__main__':main()
