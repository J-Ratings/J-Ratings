"""Compare all month ends and stress-test the disputed leaders without writing production data."""
from collections import Counter, defaultdict
from itertools import groupby
from operator import itemgetter
import csv, heapq
from integrity_scan import P, read
from podium_report import label, month

T = P/'podium'
O = T/'leaders'
target = {x['Month']:x for x in read(T/'months.csv') if x['Previous']!=x['Revised']}
assert len(target)==24
years = {d[:4] for d in target}

def output(file, header, rows):
    with (O/file).open('w',newline='',encoding='utf-8-sig') as f:
        w=csv.writer(f)
        w.writerow(header.split())
        w.writerows(rows)

def entries(folder):
    with (folder/'candidate_ratings.csv').open(encoding='utf-8-sig') as f:
        reader=csv.reader(f)
        next(reader)
        yield from reader

def snapshot(history,eligible):
    results, active = {}, {}
    cursor = 1857*12
    def close(stop):
        nonlocal cursor
        while cursor<stop:
            cutoff = cursor-(60 if cursor<1900*12 else 12)
            for n in [n for n in active if active[n][1]<=cutoff]:
                del active[n]
            if len(active)>=10:
                top = heapq.nsmallest(2,active,key=lambda n:(-active[n][0],n))
                results[label(cursor)] = [(n,active[n][0]) for n in top]
            cursor+=1
    for ym,rows in groupby(history,lambda x:x[0][:7]):
        t=month(ym)
        close(t)
        for _,w,b,_,rw,rb,*_ in rows:
            if w in eligible: active[w]=float(rw),t
            if b in eligible: active[b]=float(rb),t
    close(t+1)
    return results

def summary(folder):
    counts=Counter()
    last={}
    for d,w,b,*_ in entries(folder):
        counts[w]+=1
        counts[b]+=1
        last[w]=last[b]=d
    eligible={n for n in counts if n!='NN' and counts[n]>=(10 if last[n]<'1950' else 50)}
    return snapshot(entries(folder),eligible),eligible

def leader(top):return top[0][0]
def margin(top):return top[0][1]-top[1][1]
def full(top):
    return [leader(top),round(top[0][1],3),top[1][0],round(top[1][1],3),round(margin(top),3)]

def verify():
    changes={r['Seq']:r for r in read(O/'dates.csv')}
    removed={r['Seq']:r for r in read(O/'removed.csv')}
    additions=list(read(O/'restored.csv'))
    assert not set(changes)&set(removed)
    # Verify all unchanged rows and the original order within dates as well.
    def frozen(folder):
        for d,w,b,s,_,_,ev,rd,i in entries(folder):
            yield d,w,b,s,ev,rd,i
    expected=[]
    for d,w,b,s,e,rd,i in frozen(T):
        seq=i.removeprefix('archive-adb6eb51-')
        if seq in removed:
            r=removed.pop(seq)
            assert (w,b,e)==(r['White'],r['Black'],r['Event'])
            continue
        if seq in changes:
            r=changes.pop(seq)
            assert d==r['OldDate']
            d,rd=r['Date'],r['Round'] or rd
        expected.append((d,w,b,s,e,rd,i))
    assert not removed and not changes
    for x in additions:
        i='|'.join(['review',x['Event'],x['Round'],x['Hash']])
        expected.append((x['Date'],x['White'],x['Black'],x['WhiteScore'],x['Event'],x['Round'],i))
    expected.sort(key=itemgetter(0))
    assert len(expected)==1215182
    for j,row in enumerate(frozen(O)):
        assert expected[j]==row,(j,expected[j],row)
    assert j+1==len(expected)

def stress(eligible,current):
    # Verify the fixed-start implementation against every R game through 1980 first.
    starts={x['name']:float(x['performance_rating']) for x in read(O/'candidate_starts.csv')}
    unknown={x['Seq'] for x in read(P/'calendar/local.csv') if x['Date'][:4] in years
             and x['Raw'].endswith('.??.??')}
    original=[]
    flags={'7350':'anonymous','7352':'anonymous','65522':'unassigned'}
    for day,w,b,s,rw,rb,ev,rd,i in entries(O):
        if day[:4]>'1980':break
        moving=day.endswith('-07-01') and i.removeprefix('archive-adb6eb51-') in unknown
        flag=flags.get(i.removeprefix('archive-adb6eb51-'))
        original.append((day,w,b,float(s),float(rw),float(rb),flag,moving))
    assert sum(x[-2] is not None for x in original)==3
    print('Year-only 1 July rows tested',sum(x[-1] for x in original),flush=True)
    def simulate(md,omit=None):
        rating=defaultdict(lambda:2450.,starts)
        rating['NN']=2000.
        count=Counter()
        def when(x):
            return x[0][:5]+md if md and x[-1] else x[0]
        for x in sorted(original,key=when):
            d,w,b,s,rw,rb,flag,_=x
            if omit and flag==omit:continue
            delta=s-1/(1+10**((rating[b]-rating[w])/400))
            if w!='NN':rating[w]+=delta*(20 if b=='NN' else 1+.38*min(50,count[b]))
            if b!='NN':rating[b]-=delta*(20 if w=='NN' else 1+.38*min(50,count[w]))
            count[w]+=1
            count[b]+=1
            if not md and not omit:
                assert max(abs(rating[w]-rw),abs(rating[b]-rb))<1e-5,(d,w,b,rating[w],rw,rating[b],rb)
            yield when(x),w,b,s,rating[w],rating[b]
    test=snapshot(simulate(None),eligible)
    assert all(leader(test[m])==leader(current[m]) for m in target)
    cases=[snapshot(simulate(None,k),eligible) for k in ('anonymous','unassigned')]
    output('omission_tests.csv','Month Reviewed Gap WithoutTwoNN GapNN WithoutUnassigned GapUnassigned',
           [[m,leader(current[m]),round(margin(current[m]),3),
             leader(cases[0][m]),round(margin(cases[0][m]),3),
             leader(cases[1][m]),round(margin(cases[1][m]),3)] for m in target])
    return [snapshot(simulate(md),eligible) for md in ('04-01','10-01')]

def main():
    verify()
    print('Full input check passed',flush=True)
    before,_=summary(T)
    current,eligible=summary(O)
    assert len(current)==2039 and before.keys()==current.keys()
    changed=[m for m in before if leader(before[m])!=leader(current[m])]
    assert all(leader(before[m])==v['Revised'] for m,v in target.items())
    output('all_months.csv','Month Before Rating Second Rating2 Gap After NewRating NewSecond NewRating2 NewGap',
           [[m,*full(before[m]),*full(current[m])] for m in current])
    print('Changed leaders',len(changed),changed,flush=True)
    print('Retained',sum(m not in changed for m in target),'of',len(target),flush=True)
    early,late=stress(eligible,current)
    rows=[]
    for m,v in target.items():
        sensitive=any(leader(result[m])!=leader(current[m]) for result in (early,late))
        rows.append([m,v['Previous'],*full(before[m]),*full(current[m]),leader(early[m]),leader(late[m]),int(sensitive)])
        print(m,*(leader(t[m]).split(',')[0]+' +%.2f'%margin(t[m]) for t in (before,current,early,late)))
    output('review.csv','Month Original Podium Rating Second Rating2 Gap Reviewed NewRating NewSecond NewRating2 NewGap AprilTest OctoberTest Sensitive',rows)
    print('Sensitive',sum(row[-1] for row in rows),'thin',sum(margin(current[m])<5 for m in target))

if __name__=='__main__':
    main()
