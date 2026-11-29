"""Small offline country-extraction check using cached pages and reviewed fields.

Does not start the 673-player acquisition or change the public site.
The two reviewed text fixtures were checked against Wikipedia on 2026-11-29;
they test parsing only, not the HTTP/HTML acquisition of those two pages.
"""
import importlib.util
from pathlib import Path

spec=importlib.util.spec_from_file_location('yearly',Path(__file__).with_name('yearly_player_countries.py'))
y=importlib.util.module_from_spec(spec);spec.loader.exec_module(y)


def main():
    entities=y.load_entities();countries={}
    for item in entities.values():
        for prop in ('P1532','P27'):
            for row in y.h.claims(item,prop):
                value=y.h.value(row)
                if isinstance(value,dict) and value.get('id') in entities:
                    country=entities[value['id']]
                    if country.get('labels',{}).get('en'):countries[value['id']]=country
    samples={
        'Alexander Alekhine':[(1930,'Q142'),(1910,None)],
        'Vlastimil Hort':[(1972,'Q33946'),(1988,None),(1995,'Q183')],
        'Georgy Agzamov':[(1985,'Q15180')],
        'Michael Adams (chess player)':[(1995,'Q21')],
        'Nodirbek Abdusattorov':[(2020,'Q265')],
        'Capablanca':[(1930,'Q241')],
        'Max Euwe':[(1937,'Q55')],
        'Simen Agdestein':[]}
    reports=[]
    for file in y.h.CACHE.glob('*.json'):
        parsed=y.h.read(file).get('parse',{});title=parsed.get('title','')
        for fragment,checks in samples.items():
            if fragment not in title:continue
            parser=y.c.CountryCell();parser.feed(parsed['text']['*'])
            report=dict(profile=title,origin='cached Wikipedia HTML',cache_file=file.name,fields=parser.fields,checks=[])
            for year,expected in checks:
                actual,status=y.history_at_year(y.country_history(parser.fields[0],countries),year) if len(parser.fields)==1 else (None,'no_unique_country_field')
                assert actual==expected,(title,year,actual,expected,status)
                report['checks'].append(dict(year=year,country=actual,status=status))
            reports.append(report)
    fixtures=[('Anatoly Karpov','Soviet Union (until 1991)\nRussia (since 1991)',[(1972,'Q15180'),(1991,None),(1995,'Q159')]),
              ('Viktor Korchnoi','Soviet Union (until 1977)\nStateless (1977–1979)\nSwitzerland (from 1979)',[(1972,'Q15180'),(1978,None),(1985,'Q39')])]
    # This parser fixture supplies the reviewed country label explicitly;
    # Switzerland's country entity is not in the local download cache yet.
    fixture_countries=dict(countries,Q39=dict(id='Q39',labels=dict(en=dict(value='Switzerland'))))
    for title,text,checks in fixtures:
        report=dict(profile=title,origin='manually reviewed Wikipedia Country field; parsing fixture',source='https://en.wikipedia.org/wiki/'+title.replace(' ','_'),fields=[text],checks=[])
        for year,expected in checks:
            actual,status=y.history_at_year(y.country_history(text,fixture_countries),year)
            assert actual==expected,(title,year,actual,expected,status)
            report['checks'].append(dict(year=year,country=actual,status=status))
        reports.append(report)
    assert len(reports)==10,len(reports)
    y.h.write(y.OUT/'sample_extraction_check.json',reports)
    for report in reports:print(report['profile']+': '+str(report['checks'] or 'No Country infobox; requires another source'))
    print('10 profiles checked; explicit unresolved cases retained. Public website unchanged.')


if __name__=='__main__':main()
