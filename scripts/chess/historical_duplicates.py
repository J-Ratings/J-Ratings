"""Build a review-only duplicate ledger from one historical_evidence run."""
import csv
import hashlib
import mmap
import re
import sys
from collections import Counter, defaultdict
from datetime import date, datetime
from pathlib import Path
from historical_evidence import AJ, BASE, HEAD, scanner


def read(path):
    with path.open(encoding='utf-8-sig', newline='') as f:
        yield from csv.DictReader(f)


def precision(raw):
    y, m, d = raw.split('.')
    month = 0 if m in ('00', '??') else int(m)
    day = 0 if d in ('00', '??') else int(d)
    if day and not month:
        raise ValueError(raw)
    date(int(y), month or 1, day or 1)
    return (int(y), month, day)


def moves(db, row):
    start = int(row['OffsetOrGame'])
    end = db.find(b'\n[Event "', start + 1)
    block = db[start:end if end >= 0 else len(db)].replace(b'\r', b'')
    header, _, body = block.partition(b'\n\n')
    tags = {k.decode(): v.decode('utf8', 'replace') for k, v in HEAD.findall(header)}
    tokens = scanner.mainline(body.decode('utf8', 'replace'))
    digest = hashlib.sha256(' '.join(tokens).encode()).hexdigest()
    if (not block.startswith(b'[Event "') or digest != row['MoveHash']
            or len(tokens) != int(row['Plies'])
            or any(tags.get(k, '').strip() != row[col].strip() for k, col in
                   [('Date','OriginalDate'), ('Result','Result'), ('Round','Round'), ('Event','Event')])):
        raise ValueError('Source changed at Seq ' + row['Seq'])
    return tokens


def rnd(r):
    return r['Round'].strip().strip('?.- ') or ''


def decide(a, b, stats):
    reasons = []
    try:
        x, y = [precision(r['OriginalDate']) for r in (a,b)]
        if any(i and j and i != j for i,j in zip(x,y)):
            reasons.append('date conflict')
    except ValueError:
        reasons.append('irregular date')
    if a['Flags'] or b['Flags']:
        reasons.append('eligibility')
    if a['Source'] != AJ or b['Source'] != AJ:
        reasons.append('verify mentor source')
    if a['TC'] != b['TC']:
        reasons.append('time control differs')
    ra, rb = rnd(a), rnd(b)
    if ra and rb and ra != rb:
        reasons.append('round conflict')
    if reasons:
        return 'review', ', '.join(reasons)
    if x != y:
        winner = 'A' if x > y else 'B'
        if (winner == 'A' and rb and not ra) or (winner == 'B' and ra and not rb):
            return 'review', 'complementary date and round'
        return winner, 'more precise date'
    if ra != rb:
        return ('A' if ra else 'B'), 'known round'
    def score(r):
        generic = re.fullmatch(r'(it|open|ch|match|tournament|\?)',r['Event'],re.I)
        return (not generic, len(stats[r['Event']]), -int(r['Seq']))
    return ('A' if score(a)>score(b) else 'B'), 'compatible metadata, event specificity then round variety then earlier Seq'


def main(src):
    pairs = list(read(src/'priority_duplicates.csv'))
    ids = {p['Seq'+s] for p in pairs for s in 'AB'}
    if len(ids) != 2*len(pairs) or not pairs:
        raise ValueError('Expected disjoint pairs')
    rows = {}
    for r in read(src/'repeated_moves.csv'):
        if r['Seq'] in ids:
            if r['Seq'] in rows:
                raise ValueError('Repeated Seq')
            rows[r['Seq']] = r
    groups = defaultdict(lambda: defaultdict(Counter))
    def group(a,b):
        return groups[(a['Date'][:4], *sorted([a['Event'],b['Event']]))]
    for p in pairs:
        a,b = [rows[p['Seq'+s]] for s in 'AB']
        if (a['Date'][:4]!=b['Date'][:4] or a['Event']==b['Event'] or int(p['Plies'])<40
                or any(a[k]!=p[k] or b[k]!=p[k] for k in ('White','Black','Result','Plies','MoveHash'))):
            raise ValueError('Inconsistent pair ' + a['Seq'])
        for r in (a,b):
            group(a,b)[r['Event']][rnd(r)] += 1
    out = src.parent/('duplicate_review_'+datetime.now().strftime('%Y%m%d_%H%M%S_%f'))
    out.mkdir()
    counts = Counter()
    with (BASE/'source'/AJ).open('rb') as f, mmap.mmap(f.fileno(),0,access=mmap.ACCESS_READ) as db, \
            (out/'decisions.tmp').open('w',newline='',encoding='utf-8-sig') as log:
        w = csv.writer(log)
        w.writerow(['Decision','KeepSeq','SetAsideSeq','Reason','PossibleDefaultRoundSeq',
                    *pairs[0], *[k+s for s in 'AB' for k in ('Source','OffsetOrGame','TC','Flags')]])
        for p in pairs:
            a,b = [rows[p['Seq'+s]] for s in 'AB']
            stats = group(a,b)
            default = ''
            for r,other in ((a,b),(b,a)):
                c = stats[r['Event']]
                if set(c)=={'1'} and c['1']>=10 and len(set(stats[other['Event']])-{''})>=3:
                    default = r['Seq']
            choice,why = decide(a,b,stats)
            keep = drop = ''
            if choice != 'review':
                if moves(db,a)!=moves(db,b):
                    raise ValueError('Different mainlines')
                keep, drop = (a,b) if choice=='A' else (b,a)
                keep, drop = keep['Seq'], drop['Seq']
            status = 'proposed' if keep else 'review'
            counts[status]+=1
            counts[why]+=1
            if default and not keep:
                counts['held with possible default']+=1
            w.writerow([status,keep,drop,why,default,*p.values(),
                        *[r[k] for r in (a,b) for k in ('Source','OffsetOrGame','TC','Flags')]])
    (out/'decisions.tmp').rename(out/'decisions.csv')
    (out/'summary.txt').write_text(f'Input {src.name}\nPairs {len(pairs)}\n'+
        ''.join(f'{k} {v}\n' for k,v in counts.most_common()),encoding='utf8')
    print(out, counts)


if __name__ == '__main__':
    main(Path(sys.argv[1]))

