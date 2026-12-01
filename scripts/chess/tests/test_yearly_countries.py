import importlib.util
from pathlib import Path
import unittest
import tempfile
from unittest.mock import patch

spec=importlib.util.spec_from_file_location('yearly',Path(__file__).resolve().parents[1]/'yearly_player_countries.py')
y=importlib.util.module_from_spec(spec);spec.loader.exec_module(y)


class YearlyCountries(unittest.TestCase):
    def test_british_team_cutoffs(self):
        england=dict(flag='gb-eng',country_label='England')
        self.assertEqual(y.british_display(england,1936)['flag'],'gb')
        self.assertEqual(y.british_display(england,1937),england)
        scotland=dict(flag='gb-sct',country_label='Scotland')
        self.assertEqual(y.british_display(scotland,1932)['flag'],'gb')
        self.assertEqual(y.british_display(scotland,1933),scotland)
        exception={**scotland,'british_representation_documented':True}
        self.assertEqual(y.british_display(exception,1930),exception)
        self.assertEqual(y.british_display(dict(flag='fr',country_label='France'),1920)['flag'],'fr')

    def test_german_display_boundaries(self):
        for flag in ('de','wd-q43287','wd-q27306','wd-q153015'):
            for year,expected in [(1860,'de'),(1871,'wd-q43287'),(1918,'wd-q43287'),(1919,'de'),(1940,'de'),(2000,'de')]:
                self.assertEqual(y.historical_state_display(dict(flag=flag,country_label='old'),year)['flag'], 'wd-q27306' if flag=='wd-q27306' and year<1871 else expected)
        self.assertEqual(y.historical_state_display(dict(flag='wd-q16957'),1960)['flag'],'wd-q16957')
        self.assertEqual(y.historical_state_display(dict(flag='wd-q16957'),1991)['flag'],'de')
        self.assertEqual(y.historical_state_display(dict(flag='fr'),1900)['flag'],'fr')

    countries={qid:dict(id=qid,labels=dict(en=dict(value=label))) for qid,label in [('Q15180','Soviet Union'),('Q159','Russia'),('Q39','Switzerland')]}

    def test_separate_spells_for_one_country(self):
        history=y.country_history('Russia (1918–1926; 1930–1932)\nSwitzerland (1926–1930)',self.countries)
        self.assertEqual(y.history_at_year(history,1931)[0],'Q159')
        self.assertEqual(y.history_at_year(history,1928)[0],'Q39')
        self.assertIsNone(y.history_at_year(history,1930)[0])

    def test_historical_state_display_respects_transfers_and_boundaries(self):
        fact=dict(flag='at',country_label='Austria',basis='biography_nationality')
        self.assertEqual(y.historical_state_display(fact,1860)['country_label'],'Austrian Empire')
        self.assertEqual(y.historical_state_display(fact,1900)['country_label'],'Austria-Hungary')
        self.assertEqual(y.historical_state_display(fact,1920),fact)
        foreign={**fact,'status':'explicit_country_period'}
        self.assertEqual(y.historical_state_display(foreign,1900),foreign)
        czech=dict(flag='cz',country_label='Czechia',basis='biography_nationality')
        self.assertEqual(y.historical_state_display(czech,1930)['country_label'],'Czechoslovakia')
        self.assertEqual(y.historical_state_display(czech,1943),czech)
        self.assertEqual(y.historical_state_display(dict(flag='de',country_label='Germany'),1900)['flag'],'wd-q43287')

    def test_country_transfer(self):
        text='Soviet Union (until 1991)\nRussia (since 1991)'
        self.assertEqual(y.sporting_at_year(text,self.countries,1972)[0],'Q15180')
        self.assertEqual(y.sporting_at_year(text,self.countries,1992)[0],'Q159')
        self.assertIsNone(y.sporting_at_year(text,self.countries,1991)[0])

    def test_open_ended_transfer(self):
        text='Soviet Union (1960–1976)\nSwitzerland (1978–present)'
        self.assertEqual(y.sporting_at_year(text,self.countries,1985)[0],'Q39')
        self.assertIsNone(y.sporting_at_year(text,self.countries,1977)[0])

    def test_unknown_and_multiple_undated_held(self):
        self.assertIsNone(y.sporting_at_year('Soviet Union\nRussia',self.countries,1972)[0])
        self.assertIsNone(y.sporting_at_year('Atlantis',self.countries,1972)[0])

    def test_no_latest_federation_fallback(self):
        self.assertIsNone(y.sporting_at_year('Russia (since 1992)',self.countries,1972)[0])

    def test_single_country_history_applies_throughout_career(self):
        history=y.country_history('Soviet Union',self.countries)
        self.assertEqual(history['status'],'single_country')
        self.assertFalse(history['needs_review'])
        for year in (1960,1972,1985):self.assertEqual(y.history_at_year(history,year)[0],'Q15180')

    def test_country_changes_collected_once(self):
        history=y.country_history('Soviet Union (until 1991)\nRussia (since 1991)',self.countries)
        self.assertEqual(len(history['entries']),2)
        self.assertEqual(y.history_at_year(history,1972)[0],'Q15180')
        self.assertEqual(y.history_at_year(history,2000)[0],'Q159')
        self.assertIsNone(y.history_at_year(history,1991)[0])

    def test_chain_end_date_is_not_successor_start_date(self):
        countries=dict(self.countries,Q16=dict(id='Q16',labels=dict(en=dict(value='Canada'))))
        history=y.country_history('Soviet Union → Russia (until 2015)\nCanada (since 2015)',countries)
        self.assertEqual(y.history_at_year(history,1988),('Q15180','inferred_soviet_chain'))
        self.assertEqual(y.history_at_year(history,1991)[0],'Q15180')
        self.assertEqual(y.history_at_year(history,1992)[0],'Q159')
        self.assertEqual(y.history_at_year(history,2020),('Q16','explicit_country_period'))
        self.assertTrue(history['needs_review'])

    def test_other_country_chain_not_collapsed_to_last_country(self):
        history=y.country_history('Russian Empire → Russia (until 1920)',self.countries)
        self.assertIsNone(y.history_at_year(history,1910)[0])

    def test_explicit_period_not_blocked_by_undated_later_country(self):
        countries=dict(self.countries,DE=dict(labels=dict(en=dict(value='West Germany'))),US=dict(labels=dict(en=dict(value='United States'))))
        history=y.country_history('West Germany (1949–1953)\nUnited States',countries)
        self.assertEqual(y.history_at_year(history,1950)[0],'DE')
        self.assertIsNone(y.history_at_year(history,1960)[0])

    def test_reviewed_country_data_has_existing_assets_and_disjoint_periods(self):
        data=y.h.read(Path(__file__).resolve().parents[1]/'reviewed_country_histories.json')
        periods={}
        for row in data:
            self.assertTrue((y.h.ROOT/'flags'/(row['flag']+'.svg')).exists())
            self.assertTrue(row['source'].startswith('https://'))
            for name in row['names']:
                for previous in periods.get(name,[]):self.assertTrue(row['end']<previous['start'] or row['start']>previous['end'])
                periods.setdefault(name,[]).append(row)

    def test_undated_changes_need_review(self):
        history=y.country_history('Soviet Union\nRussia',self.countries)
        self.assertTrue(history['needs_review'])
        self.assertIsNone(y.history_at_year(history,1972)[0])

    def test_missing_country_not_replaced_by_citizenship(self):
        history=y.country_history(None,self.countries)
        self.assertEqual(history['status'],'missing_wikipedia_country_field')
        self.assertIsNone(y.history_at_year(history,1972)[0])

    def test_soviet_fallback_requires_documented_successor_history(self):
        report=dict(country_history=dict(entries=[dict(text='Soviet Union → Russia',dated=False)]),source='wiki')
        self.assertEqual(y.soviet_fallback(report,1985,dict(flag='ru'))['flag'],'wd-q15180')
        self.assertEqual(y.soviet_fallback(report,1991,dict(flag='ru'))['flag'],'wd-q15180')
        self.assertEqual(y.soviet_fallback(report,1992,dict(flag='ru'))['flag'],'ru')
        self.assertIsNone(y.soviet_fallback(report,1900,dict(flag='ru')))
        self.assertIsNone(y.soviet_fallback({},1985,dict(flag='ru')))

    def test_soviet_fallback_excludes_foreign_transfers(self):
        for text in ['Soviet Union → Switzerland','Soviet Union → Russia → France']:
            report=dict(country_history=dict(entries=[dict(text=text,dated=False)]))
            self.assertIsNone(y.soviet_fallback(report,1985,dict(flag='ru')))

    def test_soviet_fallback_respects_documented_earlier_exit(self):
        report=dict(country_history=dict(entries=[dict(text='Soviet Union (until 1977)',country_id='Q15180',dated=True,start=0,end=1977),
            dict(text='Russia',dated=False)]))
        self.assertIsNone(y.soviet_fallback(report,1985,dict(flag='ru')))

    def test_structured_sporting_period_does_not_expire_into_fallback(self):
        claim=dict(mainsnak=dict(datavalue=dict(value=dict(id='Q159'))),qualifiers=dict(P580=[dict(datavalue=dict(value=dict(time='+1992-01-01T00:00:00Z')))]))
        item=dict(claims=dict(P1532=[claim]))
        self.assertIsNone(y.structured_sport(item,1972))
        self.assertEqual(y.structured_sport(item,2000),'Q159')

    def test_apply_changes_flag_not_ratings_or_live_profile(self):
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);folder=root/'Chess/data/classical';folder.mkdir(parents=True)
            (root/'Chess/home').mkdir();(root/'Chess/home/index.html').write_text('test',encoding='utf-8')
            row=dict(name='Player',id='p',era=1972,elo=2731,flag='ru',federation='RUS')
            y.h.write(folder/'era_starts.json',[row]);y.h.write(folder/'players.json',[row])
            evidence={'Player':dict(years={'1972':dict(flag='wd-q15180',country_label='Soviet Union',source='source',status='explicit_country_period')})}
            with patch.object(y.h,'ROOT',root),patch.object(y,'POOLS',('classical',)):
                y.apply_evidence(evidence)
            result=y.h.read(folder/'era_starts.json')[0]
            self.assertEqual(result['flag'],'wd-q15180');self.assertEqual(result['elo'],2731)
            self.assertEqual(result['id'],'p');self.assertEqual(y.h.read(folder/'players.json')[0]['flag'],'ru')

    def test_unresolved_history_preserves_and_restores_existing_flags(self):
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);folder=root/'Chess/data/classical';folder.mkdir(parents=True)
            (root/'Chess/home').mkdir();(root/'Chess/home/index.html').write_text('test',encoding='utf-8')
            y.h.write(folder/'players.json',[dict(name='Cleared',flag='wd-q15180',historical_country_label='Soviet Union')])
            y.h.write(folder/'era_starts.json',[dict(name='Cleared',era=1977,elo=2755,flag=''),dict(name='Kept',era=1977,elo=2700,flag='hu')])
            evidence={name:dict(years={'1977':dict(status='unresolved_country_entry')}) for name in ('Cleared','Kept')}
            with patch.object(y.h,'ROOT',root),patch.object(y,'POOLS',('classical',)):
                y.apply_evidence(evidence)
            rows=y.h.read(folder/'era_starts.json')
            self.assertEqual(rows[0]['flag'],'wd-q15180');self.assertEqual(rows[0]['elo'],2755)
            self.assertEqual(rows[1]['flag'],'hu');self.assertTrue(rows[0]['country_history_pending'])

    def test_broad_post_soviet_rule_and_dated_exception(self):
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);folder=root/'Chess/data/classical';folder.mkdir(parents=True)
            (root/'Chess/home').mkdir();(root/'Chess/home/index.html').write_text('test',encoding='utf-8')
            rows=[dict(name='Unmatched',era=year,flag='ru',elo=2700) for year in (1910,1985,1995)]
            rows.append(dict(name='Dated',era=1985,flag='ru',elo=2600))
            y.h.write(folder/'era_starts.json',rows);y.h.write(folder/'players.json',[])
            evidence={'Dated':dict(years={'1985':dict(flag='ru',country_label='Russia',source='source',status='explicit_country_period')})}
            with patch.object(y.h,'ROOT',root),patch.object(y,'POOLS',('classical',)):
                y.apply_evidence(evidence)
            rows=y.h.read(folder/'era_starts.json')
            self.assertEqual([r['flag'] for r in rows],['ru','wd-q15180','ru','ru'])
            self.assertEqual(rows[1]['historical_country_basis'],'post_soviet_display_fallback')
            self.assertTrue(rows[1]['country_history_pending'])


if __name__=='__main__':unittest.main()
