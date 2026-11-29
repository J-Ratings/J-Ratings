"""Missing-flag fallback from explicit, sourced nationality in biography leads.

Never downloads, guesses from names/birthplaces, or changes rating identities.
The flags denote documented general nationality, not a dated sporting country.
"""
from html.parser import HTMLParser
import importlib.util
import json
from pathlib import Path
import re
from urllib.parse import urlencode, quote

spec=importlib.util.spec_from_file_location('historical',Path(__file__).with_name('historical_player_metadata.py'))
h=importlib.util.module_from_spec(spec);spec.loader.exec_module(h)
OUT=h.OUT/'nationality_fallback'

# General nationality vocabulary, not individual-player exceptions. Modern
# national flags are deliberately identified as nationality in the website.
NATIONALITIES={
    'American':('United States','us'),'British':('United Kingdom','gb'),
    'English':('England','gb-eng'),'Scottish':('Scotland','gb-sct'),
    'Welsh':('Wales','gb-wls'),'Irish':('Ireland','ie'),
    'French':('France','fr'),'German':('Germany','de'),
    'Austrian':('Austria','at'),'Hungarian':('Hungary','hu'),
    'Polish':('Poland','pl'),'Russian':('Russia','ru'),
    'Latvian':('Latvia','lv'),'Estonian':('Estonia','ee'),
    'Lithuanian':('Lithuania','lt'),'Armenian':('Armenia','am'),
    'Georgian':('Georgia','ge'),'Ukrainian':('Ukraine','ua'),
    'Swiss':('Switzerland','ch'),'Czech':('Czechia','cz'),
    'Slovak':('Slovakia','sk'),'Serbian':('Serbia','rs'),
    'Croatian':('Croatia','hr'),'Slovenian':('Slovenia','si'),
    'Dutch':('Netherlands','nl'),'Danish':('Denmark','dk'),
    'Swedish':('Sweden','se'),'Norwegian':('Norway','no'),
    'Finnish':('Finland','fi'),'Icelandic':('Iceland','is'),
    'Italian':('Italy','it'),'Spanish':('Spain','es'),
    'Portuguese':('Portugal','pt'),'Cuban':('Cuba','cu'),
    'Argentine':('Argentina','ar'),'Argentinian':('Argentina','ar'),
    'Brazilian':('Brazil','br'),'Canadian':('Canada','ca'),
    'Australian':('Australia','au'),'New Zealand':('New Zealand','nz'),
    'Romanian':('Romania','ro'),'Bulgarian':('Bulgaria','bg'),
    'Greek':('Greece','gr'),'Indian':('India','in'),
    'Chinese':('China','cn'),'Japanese':('Japan','jp'),
    'Filipino':('Philippines','ph'),'Israeli':('Israel','il'),
    'Soviet':('Soviet Union',''),'Yugoslav':('Yugoslavia',''),
    'Yugoslavian':('Yugoslavia',''),'Czechoslovak':('Czechoslovakia',''),
    'Czechoslovakian':('Czechoslovakia','')
}


class LeadParagraphs(HTMLParser):
    def __init__(self):
        super().__init__();self.tables=0;self.suppressed=0
        self.active=False;self.bold=False;self.text=[];self.paragraphs=[]

    def handle_starttag(self,tag,attrs):
        if tag=='table':self.tables+=1
        if tag in ('script','style'):self.suppressed+=1
        if tag=='p' and not self.tables and not self.suppressed:
            self.active=True;self.bold=False;self.text=[]
        if tag in ('b','strong') and self.active:self.bold=True

    def handle_endtag(self,tag):
        if tag=='p' and self.active:
            if self.bold:self.paragraphs.append(' '.join(''.join(self.text).split()))
            self.active=False
        if tag=='table':self.tables=max(0,self.tables-1)
        if tag in ('script','style'):self.suppressed=max(0,self.suppressed-1)

    def handle_data(self,data):
        if self.active and not self.tables and not self.suppressed:self.text.append(data)


def nationality_from_html(html):
    parser=LeadParagraphs();parser.feed(html)
    for paragraph in parser.paragraphs[:1]:
        # Only the introductory predicate, never birthplace, ancestry, or a
        # later sentence about a different player mentioned in the biography.
        hit=re.search(r'\b(?:was|is)\s+(?:an?|the)\s+([^.;!?]{1,140}?)\bchess\b',paragraph,re.I)
        if not hit:continue
        clause=hit[1]
        found=[]
        for adjective,(country,flag) in NATIONALITIES.items():
            for match in re.finditer(r'(?<!\w)'+re.escape(adjective)+r'(?!\w)',clause,re.I):
                # "German-born British" or "Russian-American" is not a single
                # unambiguous nationality, and birthplace is never a shortcut.
                before=clause[match.start()-1:match.start()] if match.start() else ''
                after=clause[match.end():match.end()+1]
                if before in ('-','–','—') or after in ('-','–','—'):
                    return None,'held_compound_or_birth_description'
                found.append((country,flag,adjective))
        unique={(country,flag) for country,flag,_ in found}
        if len(unique)!=1:return None,'held_multiple_or_unknown_nationalities'
        country,flag=next(iter(unique))
        return dict(country_label=country,flag=flag,nationality=found[0][2]),'documented_nationality'
    return None,'held_no_explicit_introductory_nationality'


def main():
    path=h.OUT/'matched_players.json'
    metadata=h.read(path)
    # Use only the biography linked to the already matched Wikidata person.
    entities={}
    for file in h.CACHE.glob('*.json'):
        for qid,item in h.read(file).get('entities',{}).items():entities.setdefault(qid,{}).update(item)
    reports=[];added=0
    for row in metadata.values():
        if row.get('flag'):continue
        title=entities.get(row['wikidata_id'],{}).get('sitelinks',{}).get('enwiki',{}).get('title')
        report=dict(name=row['name'],status='held_no_cached_biography')
        if title:
            url='https://en.wikipedia.org/w/api.php?'+urlencode(dict(action='parse',page=title,prop='text',section=0,format='json'))
            try:response=h.fetch_json(url,False)['parse']
            except FileNotFoundError:response=None
            if response:
                found,status=nationality_from_html(response['text']['*'])
                report['status']=status
                if found:
                    flag=found['flag']
                    if not flag:
                        flags={known['flag'] for known in metadata.values() if known.get('country_label')==found['country_label'] and known.get('flag')}
                        flag=next(iter(flags)) if len(flags)==1 else ''
                    if flag and (h.ROOT/'flags'/(flag+'.svg')).exists():
                        source=('https://en.wikipedia.org/w/index.php?oldid='+str(response['revid']) if response.get('revid')
                                else 'https://en.wikipedia.org/wiki/'+quote(title.replace(' ','_')))
                        row.update(flag=flag,country_id='',country_label=found['country_label'],
                                   country_basis='biography_nationality',country_source=source,
                                   documented_nationality=found['nationality'])
                        report.update(status='resolved',nationality=found['nationality'],source=source)
                        added+=1
                    else:report['status']='held_no_existing_flag_asset'
        reports.append(report)
    backup=h.OUT/'matched_players.before_nationality_fallback.json'
    if added and not backup.exists():h.write(backup,h.read(path))
    h.write(path,metadata);h.write(OUT/'decisions.json',reports)
    h.enrich()
    print(json.dumps(dict(cached_profiles_checked=len(reports),nationality_flags_added=added,
                         downloads=0,ratings_changed=False)))


if __name__=='__main__':main()
