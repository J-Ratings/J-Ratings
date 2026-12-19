"""Audit only. Compare both source scores and require independent event evidence."""
from collections import Counter, defaultdict
from itertools import chain
import csv, re, mmap
import chess
from historical_duplicates import read, BASE, AJ, moves, precision
from historical_special import out,strip
from historical_evidence import HEAD, scanner

def replay(tokens):
    board=chess.Board()
    line=[]
    for i,t in enumerate(tokens,1):
        try:
            m=board.parse_san(t)
            if not m:raise ValueError()
        except ValueError:
            return i,line,''
        line.append(m.uci())
        board.push(m)
    return 0,line,board.result()

def write(name,rows):
    with (out/name).open('w',newline='',encoding='utf-8-sig') as f:
        w=csv.DictWriter(f,fieldnames=rows[0].keys())
        w.writeheader()
        w.writerows(rows)

engines={'COMP Zugzwang','HIARCS 5','KING 2.0','Comp Belle Constellation','Comp Nimzo 99',
         'Comp Saitek RISC 2500','Comp Socrates','Comp Saitek Sparc','Comp Genius 4'}
def main():
    pairs=list(read(out/'near.csv'))
    ids={p['Seq'+i] for p in pairs for i in 'AB'}
    records={r['Seq']:r for r in read(BASE/'reports/tournament_sources.csv') if r['Seq'] in ids}
    assert len(records)==len(ids)
    removed={strip(r['FullKey']) for r in read(BASE/'rebuilds/historical_special_20261219_124418/removed.csv')}
    special=[]
    freq=Counter()
    for r in read(out/'pool.csv'):
        k=strip(r['GameKey'])
        if k in removed: continue
        freq[k]+=1
        reason=''
        if engines.intersection([r['White'],r['Black']]):reason='computer participant'
        elif re.search(r'\b(?:thema|theme|thematic)\b',r['Event'],re.I):reason='thematic label'
        elif re.search(r'\bexhib(?:ition)?\b',r['Event'],re.I):reason='exhibition label'
        if reason:special.append(dict(r,Reason=reason))
    write('special_review.csv',special)
    special_keys={strip(r['GameKey']) for r in special}
    groups=defaultdict(set)
    for r in read(BASE/'reports/historical_evidence_20261219_114936/priority_duplicates.csv'):
        groups[(r['DateA'][:4],*sorted((r['EventA'],r['EventB'])))].add((r['White'],r['Black']))
    lines={}
    with (BASE/'source'/AJ).open('rb') as f,mmap.mmap(f.fileno(),0,access=mmap.ACCESS_READ) as db:
        for seq,r in records.items():
            start=int(r['OffsetOrGame'])
            end=db.find(b'\n[Event "',start+1)
            head,_,body=db[start:end if end>=0 else len(db)].replace(b'\r',b'').partition(b'\n\n')
            tags=dict(HEAD.findall(head))
            assert tags[b'Date'].decode()==r['OriginalDate'] and not tags.get(b'FEN')
            t=scanner.mainline(body.decode('utf8','replace'))
            lines[seq]=(t,*replay(t),tags[b'Result'].decode())
    degree=Counter(p['Seq'+s] for p in pairs for s in 'AB')
    for p in pairs:
        a,b=p['SeqA'],p['SeqB']
        x,ia,la,ra,resa=lines[a]
        y,ib,lb,rb,resb=lines[b]
        assert (len(x),len(y),resa,resb)==(int(p['PliesA']),int(p['PliesB']),p['ResultA'],p['ResultB'])
        assert all(records[p['Seq'+s]][k]==p[k] for s in 'AB' for k in ('White','Black'))
        ka,kb=[strip(records[i]['GameKey']) for i in (a,b)]
        support=len(groups[(p['Year'],*sorted((p['EventA'],p['EventB'])))]-{(p['White'],p['Black'])})
        exact=p['DateA']==p['DateB'] and '?' not in p['DateA'] and '.00' not in p['DateA']
        same_round=p['RoundA']==p['RoundB'] and p['RoundA'].isdigit() and int(p['RoundA'])>1
        diffs=[i+1 for i,(m,n) in enumerate(zip(x,y)) if m!=n]
        assert len(diffs)+abs(len(x)-len(y))<=2
        p.update(FailedPlyA=ia,FailedPlyB=ib,TerminalA=ra,TerminalB=rb,OtherPairings=support,
                 ExactDay=exact,SameRound=same_round,KeyA=ka,KeyB=kb,Decision='review')
        if ka in removed or kb in removed:p['Decision']='already excluded'
        elif resa!=resb:p['Decision']='result conflict'
        elif {ka,kb}&special_keys:p['Decision']='special event'
        elif max(degree[a],degree[b])>1:p['Decision']='multiple candidates'
        elif ia or ib:p['Decision']='score fails replay'
        elif la==lb:p['Decision']='identical legal moves'
        elif la[:min(len(la),len(lb))]==lb[:min(len(la),len(lb))]:p['Decision']='truncated or repeated line'
        else:p['Decision']='distinct legal moves'
        p.update(Keep='',Drop='',Basis='',SharedTail=0)
        if p['Decision'] not in ('distinct legal moves','truncated or repeated line'): continue
        if freq[ka]!=1 or freq[kb]!=1 or ka==kb: continue
        if ra not in ('*',resa) or rb not in ('*',resb):continue
        try:da,db=precision(p['DateA']),precision(p['DateB'])
        except ValueError:continue
        if any(u and v and u!=v for u,v in zip(da,db)):continue
        if not diffs:
            tail=0
        else:
            # Require an identical board (including rights and side to play)
            # followed by a substantial identical sequence of moves.
            at=max(diffs)
            def state(line):
                board=chess.Board()
                for move in line[:at]:board.push(chess.Move.from_uci(move))
                return board.fen().split()[:4]
            tail=min(len(x),len(y))-at if state(la)==state(lb) else 0
        p['SharedTail']=tail
        n=min(len(x),len(y))
        draw=resa=='1/2-1/2'
        same=p['RoundA']==p['RoundB'] and p['RoundA'].isdigit() and int(p['RoundA'])>0
        if exact and same and n>=40:
            basis='same exact date and round'
        elif support>=5 and p['EventA']!=p['EventB'] and (same_round or '1' in (p['RoundA'],p['RoundB'])) and n>=60 and tail>=24 and (not draw or same_round):
            basis='same position and continuation plus tournament overlap'
        elif not draw and support>=5 and same_round and n>=60 and not diffs:
            basis='decisive prefix plus matching round and tournament overlap'
        else:continue
        keep_a=(da,len(x))>=(db,len(y))
        p.update(Keep=ka if keep_a else kb,Drop=kb if keep_a else ka,Basis=basis)
    print(Counter(p['Basis'] for p in pairs))
    write('near_audit.csv',pairs)
    print(Counter(p['Decision'] for p in pairs),Counter(r['Reason'] for r in special))
if __name__=='__main__':main()

