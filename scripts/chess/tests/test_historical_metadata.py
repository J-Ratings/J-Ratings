import importlib.util
import json
from pathlib import Path
import tempfile
import unittest
import io
from urllib.error import HTTPError
from unittest.mock import patch

spec = importlib.util.spec_from_file_location('historical_metadata', Path(__file__).resolve().parents[1]/'historical_player_metadata.py')
h = importlib.util.module_from_spec(spec)
spec.loader.exec_module(h)


def statement(item, start=None, end=None):
    row = dict(mainsnak=dict(datavalue=dict(value=dict(id=item))), qualifiers={})
    for prop, year in (('P580',start),('P582',end)):
        if year:
            row['qualifiers'][prop]=[dict(datavalue=dict(value=dict(time=f'+{year}-01-01T00:00:00Z')))]
    return row


class HistoricalMetadata(unittest.TestCase):
    def test_historical_british_variants_use_uk(self):
        for label in ('England','Great Britain','United Kingdom of Great Britain and Ireland','United Kingdom of Great Britain and Northern Ireland'):
            self.assertTrue(h.historical_uk(dict(country_label=label)))
        self.assertFalse(h.historical_uk(dict(country_label='Ireland',flag='ie')))

    def test_annual_selection_covers_old_eras_without_selecting_lower_ranked_gaps(self):
        with tempfile.TemporaryDirectory() as temp,patch.object(h,'ROOT',Path(temp)):
            folder=Path(temp)/'Chess/data/classical';folder.mkdir(parents=True)
            players=[dict(id='early',name='Early',last_game='1860-01-01'),
                     dict(id='modern',name='Modern',last_game='1960-01-01'),
                     dict(id='lower',name='Lower',last_game='1860-01-01')]
            eras=[dict(id='early',era=1860,elo=2400),dict(id='lower',era=1860,elo=2300),
                  dict(id='modern',era=1960,elo=2900)]
            h.write(folder/'players.json',players);h.write(folder/'era_starts.json',eras)
            self.assertEqual({row['id'] for row in h.targets(1)},{'early','modern'})
            players[0].update(flag='us',gender='male');h.write(folder/'players.json',players)
            self.assertEqual({row['id'] for row in h.targets(1)},{'modern'})

    def test_full_name_middle_initial_expansion(self):
        self.assertTrue(h.compatible_name('Fischer, Robert J','Robert James Fischer'))
        self.assertTrue(h.compatible_name('Botvinnik, Mikhail URS','Mikhail Botvinnik'))

    def test_namesakes_not_collapsed(self):
        self.assertFalse(h.compatible_name('Petrosian, Tigran V','Tigran L Petrosian'))
        self.assertFalse(h.compatible_name('Botvinnik, Mikhail2','Mikhail Botvinnik'))

    def test_representative_country_uses_dated_claim(self):
        rows=[statement('USSR',1922,1991),statement('Russia',1992)]
        self.assertEqual(h.select_at_year(rows,1965),dict(id='USSR'))

    def test_several_undated_countries_held(self):
        self.assertIsNone(h.select_at_year([statement('USSR'),statement('Russia')],1965))

    def test_country_outside_known_interval_not_selected(self):
        self.assertIsNone(h.select_at_year([statement('USSR',1922,1991)],1900))

    def test_conflicting_sport_country_held(self):
        item=dict(claims=dict(P1532=[statement('Spain')],P27=[statement('Cuba',1898,1942)]))
        country,basis=h.select_country(item,1922)
        self.assertIsNone(country)
        self.assertEqual(basis,'held_conflicting_sport_and_citizenship')

    def test_soviet_russian_successor_claim_at_historical_peak(self):
        item=dict(claims=dict(P1532=[statement('Q159'),statement('Q15180')],P27=[statement('Q159'),statement('Q15180')]))
        self.assertEqual(h.select_country(item,1954)[0],dict(id='Q15180'))

    def test_end_only_later_country_not_preferred_over_supported_citizenship(self):
        item=dict(claims=dict(P1532=[statement('France',end=2013),statement('USSR')],P27=[statement('USSR',1937,1982),statement('France',1978)]))
        self.assertEqual(h.select_country(item,1969)[0],dict(id='USSR'))

    def test_other_undated_country_choices_still_held(self):
        item=dict(claims=dict(P1532=[statement('Estonia'),statement('USSR'),statement('Germany')]))
        self.assertIsNone(h.select_country(item,1955)[0])

    def test_existing_country_flag_reused_when_designs_ambiguous(self):
        with tempfile.TemporaryDirectory() as temp,patch.object(h,'ROOT',Path(temp)):
            flags=Path(temp)/'flags';flags.mkdir();(flags/'wd-q15180.svg').write_text('<svg/>')
            country=dict(id='Q15180',claims=dict(P41=[dict(mainsnak=dict(datavalue=dict(value='one.svg'))),dict(mainsnak=dict(datavalue=dict(value='two.svg')))]))
            self.assertEqual(h.ensure_flag(country,1963,False),'wd-q15180')

    def test_retry_after_respected_and_success_returned(self):
        error=HTTPError('https://example.test',429,'Too Many Requests',{'Retry-After':'120'},None)
        with tempfile.TemporaryDirectory() as temp, patch.object(h,'CACHE',Path(temp)), \
             patch.object(h,'LAST_REQUEST',0), patch.object(h.time,'sleep') as sleep, \
             patch.object(h.time,'monotonic',return_value=100),patch.object(h.time,'time',return_value=1000), \
             patch.object(h,'urlopen',side_effect=[error,io.BytesIO(b'{}')]) as opening:
            self.assertEqual(h.request_bytes('https://example.test','application/json'),b'{}')
            self.assertEqual(opening.call_count,2)
            self.assertTrue(any(call.args[0]>=120 for call in sleep.call_args_list))
            self.assertEqual(h.read(Path(temp)/'request_cooldown.json')['not_before'],1120)

    def test_existing_download_does_not_request_network(self):
        with tempfile.TemporaryDirectory() as temp,patch.object(h,'CACHE',Path(temp)),patch.object(h,'urlopen') as opening:
            url='https://example.test/data'
            path=Path(temp)/(h.hashlib.sha256(url.encode()).hexdigest()+'.json')
            h.write(path,dict(cached=True))
            self.assertEqual(h.fetch_json(url,True),dict(cached=True))
            opening.assert_not_called()

    def test_independent_nationality_source_survives_wikidata_conflict_guard(self):
        with tempfile.TemporaryDirectory() as temp,patch.object(h,'OUT',Path(temp)),patch.object(h,'CACHE',Path(temp)/'cache'):
            h.write(Path(temp)/'matched_players.json',{'Historical':dict(wikidata_id='Q1',flag='cu',country_label='Cuba',country_basis='biography_nationality',representative_year=1922)})
            h.write(Path(temp)/'cache/entity.json',dict(entities={'Q1':dict(claims=dict(P1532=[statement('Spain')],P27=[statement('Cuba')]))}))
            h.repair_cached_country_conflicts();h.refresh_cached_countries()
            self.assertEqual(h.read(Path(temp)/'matched_players.json')['Historical']['flag'],'cu')

    def test_metadata_only_fills_missing_values(self):
        with tempfile.TemporaryDirectory() as temp:
            root=Path(temp);out=root/'reference';out.mkdir()
            folder=root/'Chess/data/classical';folder.mkdir(parents=True)
            (folder/'snapshots').mkdir()
            (folder/'snapshots/years.json').write_text('[1850,1900,1965]')
            flags=root/'flags';flags.mkdir();(flags/'us.svg').write_text('<svg/>')
            players=[dict(name='Known',flag='fr',gender='female',rating=2700),dict(name='Historical',flag='',gender='',rating=2600)]
            (folder/'players.json').write_text(json.dumps(players))
            payload={name:dict(flag='us',gender='male',country_label='United States',source='https://www.wikidata.org/wiki/Q1',representative_year=1965,country_basis='country_for_sport') for name in ('Known','Historical')}
            (out/'matched_players.json').write_text(json.dumps(payload))
            with patch.object(h,'ROOT',root),patch.object(h,'OUT',out),patch.object(h,'CACHE',root/'cache'):h.enrich()
            result=json.loads((folder/'players.json').read_text())
            self.assertEqual((result[0]['flag'],result[0]['gender']),('fr','female'))
            self.assertEqual((result[1]['flag'],result[1]['gender']),('us','male'))
            self.assertEqual([row['rating'] for row in result],[2700,2600])
            self.assertEqual(json.loads((folder/'snapshots/years.json').read_text()),[1850,1900,1965])


if __name__=='__main__':unittest.main()
