"""Apply German display policy to website metadata only; no rating calculation."""
from pathlib import Path
from collections import Counter
import importlib.util,re,json
ROOT=Path(__file__).resolve().parents[2]
def module(name,file):
    spec=importlib.util.spec_from_file_location(name,Path(__file__).with_name(file))
    m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m);return m
policy=module('german_policy','german_flag_display.py')
io=module('metadata_io','historical_player_metadata.py')

def main():
    counts=Counter()
    original_path=ROOT/'Chess/pipeline_data/reference/historical_metadata/matched_players.json'
    originals=io.read(original_path) if original_path.exists() else {}
    for pool in ('classical','rapid','blitz','freestyle'):
        folder=ROOT/'Chess/data'/pool
        for path in [folder/'players.json',folder/'era_starts.json']+sorted((folder/'snapshots').glob('*.json')):
            payload=io.read(path);rows=payload if isinstance(payload,list) else payload.get('players',[])
            changed=False
            for row in rows:
                if not isinstance(row,dict):continue
                if row.get('flag') not in policy.GERMAN_FLAGS:continue
                date=(row.get('last_game') or row.get('last_date')) if path.name=='players.json' else row.get('era') or row.get('year') or row.get('season') or path.stem[:4]
                match=re.match(r'^(\d{4})',str(date or ''))
                if not match:continue
                prior={'flag':row['flag'],'country_label':row.get('historical_country_label','')}
                original=row.get('german_original_flag') or originals.get(row.get('name',''),{}).get('flag')
                if original=='wd-q27306':prior['original_german_flag']=original
                new=policy.german_display(prior,int(match[1]))
                preserve_original=original=='wd-q27306' and row.get('german_original_flag')!=original
                if prior==new and not preserve_original:continue
                if original=='wd-q27306':row['german_original_flag']=original
                row.update(flag=new['flag'],historical_country_label=new['country_label'])
                # Remove contradictory modern federation codes from imperial rows.
                if new['flag']!='de':row['federation']=''
                elif row.get('federation') in ('GDR','FRG'):row['federation']='GER'
                changed=True;counts[pool]+=1
            if changed:io.write(path,payload)
    print('German display flags corrected:',dict(counts),'; rating values unchanged.')
if __name__=='__main__':main()
