"""Public event lists. Download selected historical events sequentially, reusing cached headers."""
from calendar_fetch import get,run,folder
import re
from pathlib import Path
series=['varia/other','yu/bugojno','benelux/tilburg','benelux/ibm','gbr/philips','urs/urs','benelux/tata','esp/linares','gbr/hastings','ger/ger','esp/laspalmas','ita/reggio']
cycles=[1972,1969,1966,1963,1960,1957,1954,1951,1975,1978,1981,1984,1987,1990,1993]
def paths():
    for s in series+['wcc/wc'+str(y) for y in cycles]:
        try: html=get('ind-'+s+'.html').decode('latin1')
        except Exception as e:print(s,e);continue
        directory='ind-'+s.split('/')[0]+'/games/'
        files=re.findall('href="games/([a-zA-Z0-9_-]+).pgn"',html,re.I)
        if s=='varia/other':files=re.findall('href="(it-[a-zA-Z0-9_-]+).html"',html)
        for name in files:
            year=re.search(r'\d{4}',name)
            if not year or int(year[0])>2004 or 'playoff' in name or 'wch' in name:continue
            if s.startswith('wcc/') and not re.search(r'-(iz|cand)',name):continue
            if s=='varia/other' and not re.search('1883|montecarlo|vienna|praha|chigorin|karlsbad|hastings|1906|1914|badenbaden|sanremo|moscow|stockholm|london|kiev|leningrad|nottingham|buenos|rovinj|zagreb|tallinn|sochi|budva|marienbad|zuerich|zurich|birmingham|newyork1924|avro|brussels|hamburg|gyula|maroczy|ostend|dresden|manheim|nuremberg',name):continue
            if s=='ger/ger' and int(year[0])>1914:continue
            if s in ('esp/laspalmas','ita/reggio','gbr/hastings') and int(year[0]) not in [1924,1925,1953,1954,1955,1959,1964,1965,1967,1970,1972,1973,1976,1978,1979,1980,1981,1982,1985,1986,1988,1989,1990,1991,1992,1993,1994,1995]:continue
            yield directory+name+'.pgn'
if __name__=='__main__':
    files=list(dict.fromkeys(paths()))
    print(len(files),flush=True)
    (folder.parent/'event_paths.txt').write_text('\n'.join(files))
    run(files)
