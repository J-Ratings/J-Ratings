"""Quarantine only corroborated unplayed games in the calendar review."""
from calendar_plan import C, save, read
from collections import Counter
def main():
    sources={
        ('1899','London','Teichmann'):('it-london1899','https://www.chessarch.com/archive/0038_London/index.shtml'),
        ('1903','Vienna Gambit','Teichmann'):('','https://classicchess.com/events/vienna-kings-gambit-accepted-1903/about/'),
        ('1939','URS-ch11','Romanovsky'):('urs-1939','https://www.olimpbase.org/ind-urs/urs-1939.html'),
        ('1958','URS-ch25','Borisenko'):('urs-1958','https://classicchess.com/events/ussr-ch25-1958/about/'),
        ('1985','Taxco Interzonal','Balashov'):('wc1987-iztaxco','https://www.olimpbase.org/ind-wcc/wc1987-iztaxco.html')}
    planned={r['Seq']:r for r in read(C/'overlay.csv')}
    removed=[];review=[]
    for row in read(C/'local.csv'):
        i=row['Seq']
        if i not in planned or not row['Plies'] or int(row['Plies'])>2:continue
        loser=row['Black'] if row['Score']=='1' else row['White'] if row['Score']=='0' else ''
        k=row['Date'][:4],row['Event'],loser.split(',')[0]
        info=[i,k[0],k[1],row['White'],row['Black'],row['Score'],row['Plies'],planned[i]['Slot']]
        if k not in sources:
            review.append(info);continue
        event,url=sources[k]
        if event:
            tag,num=planned[i]['Slot'].split('#')
            assert tag==event and list(read(C/'public'/(tag+'.csv')))[int(num)-1]['Plies']=='0'
        else:assert i=='7811' and row['Black']=='Chigorin, Mikhail'
        removed.append(info+[url])
    assert Counter(x[1] for x in removed)==dict(zip(('1899','1903','1939','1958','1985'),(9,1,2,9,4)))
    cols='Seq Year Event White Black Score Plies Slot'
    save('forfeits.csv',cols+' URL',removed)
    save('short_review.csv',cols,review)
    print('Unplayed',len(removed),'Short games left unchanged for review',len(review))
if __name__=='__main__':main()
