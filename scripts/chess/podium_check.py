"""Compare actual R output with the frozen input and every staged decision."""
from integrity_scan import P,read
from collections import Counter
import csv,hashlib
T=P/'podium'
def token(*fields):
    return hashlib.sha256('|'.join(fields).encode('utf8')).digest()
def verify():
    dates={'archive-adb6eb51-'+r['Seq']:r for r in read(T/'dates.csv')}
    drops={'archive-adb6eb51-'+r['Seq']:r for r in read(T/'removed.csv')}
    expected={}
    assert not set(dates)&set(drops)
    with (P/'candidate_ratings.csv').open(encoding='utf-8-sig') as f:
        reader=csv.reader(f);next(reader)
        for d,w,b,s,_,_,e,_,key in reader:
            if key in drops:
                q=drops.pop(key)
                assert (w,b,e)==(q['White'],q['Black'],q['Event'])
                continue
            if key in dates:
                q=dates.pop(key)
                assert d==q['OldDate']
                d=q['Date']
            expected[key]=token(d,w,b,s,e)
    assert not dates and not drops
    for q in read(T/'restored.csv'):
        key='|'.join(['review',q['Event'],q['Round'],q['Hash']])
        assert key not in expected
        expected[key]=token(*(q[k] for k in ('Date','White','Black','WhiteScore','Event')))
    prev='';count=0
    with (T/'candidate_ratings.csv').open(encoding='utf-8-sig') as f:
        reader=csv.reader(f);next(reader)
        for d,w,b,s,_,_,e,_,key in reader:
            assert prev<=d and expected.pop(key)==token(d,w,b,s,e),key
            prev=d;count+=1
    assert not expected and prev=='2026-11-30'
    print(count,'rows matched the date, identity, event and outcome ledgers')
if __name__=='__main__': verify()
