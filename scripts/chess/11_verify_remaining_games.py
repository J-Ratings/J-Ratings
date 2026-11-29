"""Replay only remaining cached-source candidates; never scans PGNs or runs Elo."""
import argparse
from collections import defaultdict, Counter
import csv
import hashlib
import json
from pathlib import Path
import re
import chess


def read(path):
    with path.open(encoding='utf-8-sig', newline='') as f:
        return list(csv.DictReader(f))


def write(path, rows, fields):
    with path.open('w', encoding='utf-8-sig', newline='') as f:
        w=csv.DictWriter(f,fieldnames=fields,extrasaction='ignore')
        w.writeheader();w.writerows(rows)


def known_round(value):
    return bool(re.fullmatch(r'[0-9]+(?:\.[0-9]+)*[a-zA-Z]?',value or '')) and bool(re.search('[1-9]',value))


def replay(row):
    variant=(row.get('EvidenceVariant') or 'Standard').strip().lower()
    fen=row.get('EvidenceFEN') or ''
    is960=variant in ('chess960','fischerandom','fischer random','freestyle','960')
    if row.get('EvidenceSetup')=='1' and not fen:
        return dict(legal=False,error='missing setup position',hash='',plies=0)
    if variant not in ('standard','chess','') and not is960:
        return dict(legal=False,error='unsupported variant',hash='',plies=0)
    if is960 and not fen:
        return dict(legal=False,error='missing Chess960 setup',hash='',plies=0)
    try:
        board=chess.Board(fen,chess960=is960) if fen else chess.Board()
        if not board.is_valid():
            raise ValueError('invalid starting position')
        initial=board.fen();moves=[]
        for token in row['EvidenceMoves'].split():
            move=board.parse_san(token)
            if move not in board.legal_moves:
                raise ValueError('illegal/null move')
            moves.append(board.uci(move));board.push(move)
        if not moves:
            raise ValueError('no moves')
        digest=hashlib.sha256(json.dumps([initial,is960,moves],separators=(',',':')).encode()).hexdigest()
        return dict(legal=True,error='',hash=digest,plies=len(moves))
    except ValueError as e:
        return dict(legal=False,error=str(e),hash='',plies=0)


def decide(records, sources):
    """Return a conservative group decision plus excluded input-row references."""
    by_lookup=defaultdict(list)
    for row in sources:
        by_lookup[row['EvidenceLookupGroup']].append(row)
    needed=Counter(r['EvidenceLookupGroup'] for r in records)
    if any(not by_lookup[k] for k in needed):
        return 'NEEDS_CHECKS','missing source support',[]
    if any(not r['_proof']['legal'] for k in needed for r in by_lookup[k]):
        return 'NEEDS_CHECKS','unsupported or illegal recorded moves',[]
    hashes={r['_proof']['hash'] for k in needed for r in by_lookup[k]}
    rounds={r['EvidenceRound'] for k in needed for r in by_lookup[k] if known_round(r['EvidenceRound'])}
    min_plies=min(r['_proof']['plies'] for k in needed for r in by_lookup[k])
    if len(hashes)==1 and len(rounds)<=1 and min_plies>=20:
        # Prefer a source form with a meaningful round; no player-specific rule.
        keep=min(records,key=lambda r:(not any(known_round(s['EvidenceRound']) for s in by_lookup[r['EvidenceLookupGroup']]),int(r['CleanupInputRow'])))
        removed=[dict(CleanupInputRow=r['CleanupInputRow'],EvidenceKeptRow=keep['CleanupInputRow'],
            BoardProofHash=next(iter(hashes)),CleanupReason='Same full legal move sequence and compatible round evidence; duplicate copy')
            for r in records if r['CleanupInputRow']!=keep['CleanupInputRow']]
        return 'verified_duplicate','full legal trajectory matches; no conflicting known rounds',removed
    def possibly_same(a,b):
        if a['_proof']['hash']!=b['_proof']['hash']:
            return False
        return not (known_round(a['EvidenceRound']) and known_round(b['EvidenceRound']) and a['EvidenceRound']!=b['EvidenceRound'])
    keys=list(needed)
    for i,key in enumerate(keys):
        if needed[key]>len(by_lookup[key]):
            return 'NEEDS_CHECKS','prepared multiplicity exceeds source support',[]
        if needed[key]>1:
            candidates=by_lookup[key]
            if any(possibly_same(a,b) for x,a in enumerate(candidates) for b in candidates[x+1:]):
                return 'retained_ambiguous_source_subset','source subset cannot be uniquely assigned; all input records retained',[]
        for other in keys[i+1:]:
            if any(possibly_same(a,b) for a in by_lookup[key] for b in by_lookup[other]):
                return 'retained_ambiguous_source_subset','source subset cannot be uniquely assigned; all input records retained',[]
    return 'retained_distinct_legal_records','possible source sets have disjoint legal trajectories or different known rounds',[]


def main(inputs, source, output):
    output.mkdir(parents=True,exist_ok=True)
    records=read(inputs);sources=read(source)
    grouped=defaultdict(list);raw=defaultdict(list);memo={}
    for r in records:grouped[r['BoardGroup']].append(r)
    for r in sources:
        key=(r.get('EvidenceVariant',''),r.get('EvidenceFEN',''),r.get('EvidenceSetup',''),r['EvidenceMoves'])
        if key not in memo:memo[key]=replay(r)
        r['_proof']=memo[key];raw[r['BoardGroup']].append(r)
    decisions=[];exclusions=[];proof=[]
    for group,items in grouped.items():
        status,reason,removed=decide(items,raw[group])
        decisions.append(dict(BoardGroup=group,status=status,reason=reason,input_records=len(items)))
        for r in removed:r['BoardGroup']=group
        exclusions.extend(removed)
    for r in sources:
        p=r['_proof']
        proof.append(dict(BoardGroup=r['BoardGroup'],EvidenceLookupGroup=r['EvidenceLookupGroup'],
            SourceFile=r['SourceFile'],EvidenceSourceGame=r['EvidenceSourceGame'],EvidenceRound=r['EvidenceRound'],
            legal=p['legal'],legal_plies=p['plies'],trajectory_hash=p['hash'],error=p['error']))
    write(output/'decisions.csv',decisions,['BoardGroup','status','reason','input_records'])
    write(output/'exclusions.csv',exclusions,['BoardGroup','CleanupInputRow','EvidenceKeptRow','BoardProofHash','CleanupReason'])
    write(output/'proof.csv',proof,['BoardGroup','EvidenceLookupGroup','SourceFile','EvidenceSourceGame','EvidenceRound','legal','legal_plies','trajectory_hash','error'])
    summary=dict(groups=len(decisions),decisions=dict(Counter(r['status'] for r in decisions)),
                 additional_duplicate_copies=len(exclusions),ratings_calculated=False)
    (output/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    print(json.dumps(summary,indent=2))


if __name__=='__main__':
    parser=argparse.ArgumentParser()
    parser.add_argument('--inputs',type=Path,required=True)
    parser.add_argument('--sources',type=Path,required=True)
    parser.add_argument('--output',type=Path,required=True)
    args=parser.parse_args();main(args.inputs,args.sources,args.output)
