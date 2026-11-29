"""Investigate damaged listed names; separate display repairs from identity.

Unique official spellings repair labels only. Identity proposals additionally
require the same official ID or a uniquely supported original-rating profile.
No active policy, source games, or ratings are modified here.
"""
from collections import defaultdict
import hashlib
import importlib.util
import json
from pathlib import Path
import re
import sqlite3
import statistics
import unicodedata

spec=importlib.util.spec_from_file_location('historical',Path(__file__).with_name('historical_player_metadata.py'))
h=importlib.util.module_from_spec(spec);spec.loader.exec_module(h)
OUT=h.BASE/'reference/name_quality'


def folded(name):
    text=unicodedata.normalize('NFKD',name)
    text=''.join(char for char in text if not unicodedata.combining(char)).lower()
    text=re.sub(r'[^a-z0-9?\ufffd]+',' ',text)
    return ' '.join(text.split())


def spelling_key(name):
    return tuple(sorted(folded(name).split()))


def damaged(name):
    return bool(re.search(r'[?\ufffd\d]|Ã[\u0080-\u00bf]|Â[\u0080-\u00bf]|â[€™œ“”¦]',name))


def strip_markers(name):
    return re.sub(r'(?<=[A-Za-z\u00c0-\u024f])\d+(?=\s|,|$)','',name)


def pattern_for(name):
    # A run of question marks may represent one damaged multibyte character.
    chunks=re.split(r'([?\ufffd]+)',folded(strip_markers(name)))
    return re.compile('^'+''.join('[a-z]{1,'+str(len(part))+'}' if re.fullmatch('[?\ufffd]+',part) else re.escape(part) for part in chunks)+'$')


def rating_support(left,right):
    differences=[abs(statistics.median(left[year])-statistics.median(right[year]))
                 for year in left.keys() & right.keys() if len(left[year])>=3 and len(right[year])>=3]
    differences.sort()
    n=len(differences)
    median=statistics.median(differences) if n else None
    p90=differences[min(n-1,int((n-1)*.9+.999999))] if n else None
    maximum=max(differences) if n else None
    # A long series can tolerate one source-annotation outlier. This is a
    # separate, explicit consensus rule, not silently relaxing the old audit.
    supported=n>=8 and median<=10 and p90<=50 and maximum<=200
    return dict(years=n,median_difference=median,p90_difference=p90,max_difference=maximum,supported=supported)


def main():
    OUT.mkdir(parents=True,exist_ok=True)
    active=h.BASE/'reference/identity_resolution/active_policy.json'
    policy_bytes=active.read_bytes();policy=json.loads(policy_bytes)
    aliases={row['name']:row for row in policy['identities']}
    canon={row['canonical_name']:row for row in policy['identities']}
    normal=defaultdict(dict)
    for row in canon.values():normal[' '.join(row['canonical_name'].split())][row['player_id']]=row
    for name,group in normal.items():
        if len(group)==1:canon.setdefault(name,next(iter(group.values())))
    listed={};first={};last={}
    for pool in ('classical','rapid','blitz','freestyle'):
        folder=h.ROOT/'Chess/data'/pool
        players=h.read(folder/'players.json')
        exported={row['id']:row['name'] for row in players}
        for row in players:
            if row['name'] not in canon:continue
            known=canon[row['name']];pid=known['player_id'];listed[pid]=known
            last[pid]=max(last.get(pid,0),int(row['last_game'][:4]))
        for row in h.read(folder/'era_starts.json'):
            name=exported.get(row['id'])
            if name not in canon:continue
            pid=canon[name]['player_id'];first[pid]=min(first.get(pid,9999),int(row['era']))
    db_path=h.BASE/'cache/fide_ids/identity_index.sqlite'
    db=sqlite3.connect('file:'+db_path.as_posix()+'?mode=ro',uri=True);db.row_factory=sqlite3.Row
    healthy=defaultdict(list)
    for pid,row in listed.items():
        if not damaged(row['canonical_name']):healthy[spelling_key(row['canonical_name'])].append(pid)
    cache_path=h.BASE/'reference/consolidated_identity_draft/evidence_cache.json'
    context=h.read(cache_path)['context'] if cache_path.exists() else {}
    reports=[];repairs={};proposals=[]
    for pid,row in listed.items():
        name=row['canonical_name']
        if not damaged(name):continue
        item=dict(name=name,player_id=pid,status='held_no_unique_reference_spelling',candidates=[])
        if re.search(r'nimzo|stockfish|fritz|engine|mhz|computer',name,re.I):
            item['status']='held_possible_nonplayer';reports.append(item);continue
        candidates=[]
        if row.get('fide_id'):
            official=db.execute('SELECT * FROM players WHERE id=?',(row['fide_id'],)).fetchone()
            if official and (not official['birth'] or first[pid]>=official['birth']):candidates=[official]
        if not candidates and ',' in name:
            family=name.split(',',1)[0]
            prefix=re.split('[?\ufffd]',folded(family))[0].strip()
            if len(prefix)>=2:
                raw=db.execute('SELECT * FROM players WHERE family>=? AND family<?',(prefix,prefix+'\uffff'))
                pattern=pattern_for(name)
                candidates=[candidate for candidate in raw if pattern.fullmatch(folded(candidate['name']))
                            and (not candidate['birth'] or first[pid]>=candidate['birth'])]
        spellings={candidate['name'] for candidate in candidates}
        item['candidates']=sorted(spellings)
        if len(spellings)==1:
            clean=next(iter(spellings))
            item.update(status='official_spelling_display_repair',display_name=clean,
                        source_ids=sorted({candidate['id'] for candidate in candidates}))
            repairs[name]=dict(name=clean,source='Cached official FIDE reference',fide_ids=item['source_ids'],identity_merged=False)
            supported=[]
            for target in healthy.get(spelling_key(clean),[]):
                anchor=listed[target]
                if not anchor.get('fide_id'):continue
                if row.get('fide_id') and row['fide_id']!=anchor['fide_id']:continue
                if anchor['fide_id'] not in item['source_ids']:continue
                left={year:values for year,values in context.get(pid,{}).items() if first[pid]<=int(year)<=last[pid]}
                right={year:values for year,values in context.get(target,{}).items() if first[target]<=int(year)<=last[target]}
                proof=rating_support(left,right)
                if row.get('fide_id')==anchor['fide_id'] or proof['supported']:
                    supported.append(dict(name_a=name,name_b=anchor['canonical_name'],player_a=pid,player_b=target,
                        fide_id=anchor['fide_id'],basis='same_installed_id' if row.get('fide_id')==anchor['fide_id'] else 'long_original_rating_consensus',**proof))
            if len(supported)==1:
                proposals.extend(supported);item['identity_status']='supported_unique_proposal'
            elif len(supported)>1:item['identity_status']='held_multiple_supported_profiles'
        reports.append(item)
    db.close()
    if active.read_bytes()!=policy_bytes:raise RuntimeError('Policy changed during name investigation')
    h.write(OUT/'display_repairs.json',repairs)
    h.write(OUT/'investigation.json',reports)
    h.write(OUT/'supported_merges.json',proposals)
    h.write(OUT/'receipt.json',dict(policy_sha256=hashlib.sha256(policy_bytes).hexdigest(),
                                  code_sha256=hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
                                  official_reference=str(db_path)))
    print(json.dumps(dict(listed_names_investigated=len(reports),display_spellings_repaired=len(repairs),
                         supported_identity_proposals=len(proposals),unresolved_names=len(reports)-len(repairs),ratings_changed=False)))
    for name in ('Sokolov, Andrei1','Ljubojevi?, Ljubomir','Hrá?ek, Zbyn?k'):
        print(json.dumps(next((row for row in reports if row['name']==name),dict(name=name,status='not_listed')),ensure_ascii=True))


if __name__=='__main__':main()
