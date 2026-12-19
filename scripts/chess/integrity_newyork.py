"""Reconcile the 1927 New York open archive with the published round list."""
from collections import Counter
from datetime import date
import hashlib
import json
import re
from integrity_scan import P, BASE, read, write

NAMES = {n.split(',')[0]: n for n in (
    'Capablanca, Jose', 'Alekhine, Alexander', 'Nimzowitsch, Aron',
    'Vidmar, Milan Sr', 'Spielmann, Rudolf', 'Marshall, Frank')}
SCORES = dict(zip(NAMES, (14, 11.5, 10.5, 10, 8, 6)))
RESULT = {'1-0': 1, '1/2-1/2': .5, '0-1': 0}

def build():
    url, schedule = json.loads((P/'newyork1927.json').read_text())
    raw = (BASE/'imports/pgnmentor/NewYork1927.pgn').read_text(encoding='latin1')
    games = raw.split('[Event "')[1:]
    assert len(games) == len(schedule) == 60
    # The local PGN uses a cycle number (one meeting per pair per cycle).
    local = {}
    for i, game in enumerate(games, 1):
        tags = dict(re.findall(r'\[(\w+) "([^"]*)"', game))
        key = (int(tags['Round']), tags['White'].split(',')[0], tags['Black'].split(',')[0])
        assert key not in local
        local[key] = (tags['Result'], i, hashlib.sha256(game.encode('latin1')).hexdigest())
    rows, scores, visits, pairs = [], Counter(), Counter(), Counter()
    for item in sorted(schedule, key=lambda x:(int(x['Round']),x['Date'])):
        rd = int(item['Round'])
        day = date.fromisoformat(item['Date'].replace('.', '-')).isoformat()
        w, b = [item[side].split(',')[0] for side in ('White','Black')]
        result, i, digest = local.pop(((rd-1)//5+1,w,b))
        assert result == item['Result'] and w != b
        s = RESULT[result]
        scores[w] += s
        scores[b] += 1-s
        visits[rd,w] += 1
        visits[rd,b] += 1
        pairs[w,b] += 1
        rows.append((day,NAMES[w],NAMES[b],s,'it-newyork1927',rd,digest,url,i))
    assert not local and scores == SCORES
    assert all(visits[r,n]==1 for r in range(1,21) for n in NAMES)
    assert all(pairs[w,b]==2 for w in NAMES for b in NAMES if w!=b)
    days = [x[0] for x in rows]
    assert days==sorted(days) and (days[0],days[-1])==('1927-02-19','1927-03-24')
    drops = []
    for r in read(P/'history.csv'):
        if r['Date']>'1927-12-31': break
        if r['Date'].startswith('1927-') and r['Event'] in {'New York','New York, NY USA','New'}:
            assert all(r[k] in NAMES.values() for k in ('White','Black'))
            drops.append((r['Seq'],'New York 1927 replacement'))
    assert len(drops)==63
    keys={x[0] for x in drops}
    for f in ('withheld','dates','aliases'):
        assert keys.isdisjoint(r['Seq'] for r in read(P/(f+'.csv')))
    write('newyork_drops.csv','Seq Reason',drops)
    write('newyork_games.csv','Date White Black WhiteScore Match Round Hash URL LocalGame',rows)
    print(len(drops),'replaced with',len(rows),scores)

if __name__=='__main__':
    build()


