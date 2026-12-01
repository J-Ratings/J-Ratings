"""Stage identity matches for confirmed historical additions; no active policy writes."""
from pathlib import Path
from collections import defaultdict,Counter
import csv,json,importlib.util
ROOT=Path(__file__).resolve().parents[2]
spec=importlib.util.spec_from_file_location('compiler',ROOT/'scripts/chess/compile_pgnmentor_import.py')
c=importlib.util.module_from_spec(spec);spec.loader.exec_module(c)
BASE=c.BASE;OUT=BASE/'imports/pre1920_three_sources/confirmation'

def main():
    policy=json.loads((BASE/'reference/identity_resolution/active_policy.json').read_text(encoding='utf-8'))
    exact=defaultdict(dict);normalized=defaultdict(dict);family=defaultdict(list)
    for x in policy['identities']:
        exact[x['name']][x['player_id']]=x
        normalized[c.r.token_key(x['name'])][x['player_id']]=x
        if ',' in x['name']:family[c.r.normalized(x['name'].split(',',1)[0])].append(x)
    with (OUT/'likely_new_games.csv').open(encoding='utf-8-sig',newline='') as f:games=list(csv.DictReader(f))
    counts=Counter(n for g in games for n in (g['White'],g['Black']))
    mapping={}
    for name,count in sorted(counts.items()):
        choices=exact.get(name,{})
        method='existing_alias'
        if not choices:
            choices=normalized.get(c.r.token_key(name),{}) if c.r.full_name(name) else {};method='unique_normalized_name'
        if not choices:
            choices={x['player_id']:x for x in family[c.r.normalized(name.split(',',1)[0])] if c.names_match(name,x['name'])};method='unique_full_given_name_extension'
        if len(choices)==1:
            x=next(iter(choices.values()));row=dict(name=name,games=count,status='matched',method=method,player_id=x['player_id'],canonical_name=x['canonical_name'],candidates='')
        else:
            row=dict(name=name,games=count,status='ambiguous' if choices else 'unresolved',method='',player_id='',canonical_name='',candidates=json.dumps([dict(player_id=x['player_id'],name=x['name'],canonical_name=x['canonical_name']) for x in choices.values()],ensure_ascii=False))
        mapping[name]=row
    ready=[];held=[]
    for game in games:
        w,b=mapping[game['White']],mapping[game['Black']]
        reason=''
        if w['status']!='matched' or b['status']!='matched':reason='unresolved or ambiguous identity'
        elif w['player_id']==b['player_id']:reason='same identity on both sides'
        row=dict(game,white_id=w['player_id'],black_id=b['player_id'],canonical_white=w['canonical_name'],canonical_black=b['canonical_name'],identity_hold=reason)
        (held if reason else ready).append(row)
    # Preserve the reviewed game order and moves, replacing only matched names.
    parser_spec=importlib.util.spec_from_file_location('confirmation',ROOT/'scripts/chess/confirm_pre1920_candidates.py')
    parser=importlib.util.module_from_spec(parser_spec);parser_spec.loader.exec_module(parser)
    ready_keys={(x['source_file'],x['source_game']) for x in ready}
    parsed=list(parser.records(OUT/'likely_new_games.pgn'))
    if len(parsed)!=len(games):raise RuntimeError('Staged PGN and approved game list disagree')
    temporary=OUT/'identity_ready_games.pgn.part'
    with temporary.open('w',encoding='utf-8',newline='\n') as f:
        for game,(_,headers,moves) in zip(games,parsed):
            if any(game[k]!=headers[k] for k in ('Date','White','Black','Result','Event')):raise RuntimeError('Staged PGN record order changed')
            if (game['source_file'],game['source_game']) not in ready_keys:continue
            headers['White']=mapping[game['White']]['canonical_name']
            headers['Black']=mapping[game['Black']]['canonical_name']
            for key in ('Event','Site','Date','Round','White','Black','Result'):
                value=headers.get(key,'?').replace(chr(92),chr(92)*2).replace('"',chr(92)+'"')
                f.write(f'[{key} "{value}"]\n')
            seq=parser.tokens(moves)
            if parser.legal(seq):raise RuntimeError('Unexpected illegal mainline while staging canonical names')
            mainline=' '.join((str(i//2+1)+'. ' if i%2==0 else '')+san for i,san in enumerate(seq))
            f.write('\n'+mainline+' '+headers['Result']+'\n\n')
    temporary.replace(OUT/'identity_ready_games.pgn')
    c.a.write(OUT/'identity_matches.csv',list(mapping.values()),['name','games','status','method','player_id','canonical_name','candidates'])
    fields=list(games[0])+['white_id','black_id','canonical_white','canonical_black','identity_hold']
    c.a.write(OUT/'identity_ready_games.csv',ready,fields);c.a.write(OUT/'identity_held_games.csv',held,fields)
    summary=dict(games=len(games),names=len(mapping),name_statuses=dict(Counter(x['status'] for x in mapping.values())),match_methods=dict(Counter(x['method'] for x in mapping.values() if x['status']=='matched')),identity_ready_games=len(ready),identity_held_games=len(held),policy_id=policy['policy_id'],active_policy_changed=False,ratings_changed=False)
    (OUT/'identity_summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    print(json.dumps(summary,indent=2))
    for row in mapping.values():
        if row['status']!='matched':print(json.dumps(row,ensure_ascii=True))
if __name__=='__main__':main()
