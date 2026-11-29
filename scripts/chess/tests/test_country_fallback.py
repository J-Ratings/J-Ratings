import importlib.util
from pathlib import Path
import unittest
from unittest.mock import patch

spec=importlib.util.spec_from_file_location('country_fallback',Path(__file__).resolve().parents[1]/'resolve_historical_countries.py')
c=importlib.util.module_from_spec(spec);spec.loader.exec_module(c)
COUNTRIES={qid:dict(labels=dict(en=dict(value=name))) for qid,name in [('USSR','Soviet Union'),('Estonia','Estonia'),('Latvia','Latvia'),('Cuba','Cuba')]}


class GeneralCountryFallback(unittest.TestCase):
    def test_oversized_batches_split_automatically(self):
        calls=[]
        def api(parameters,fetch):
            ids=parameters['ids'].split('|');calls.append(ids)
            if len(ids)>1:raise c.h.DownloadTooLarge('fixture')
            return dict(entities={ids[0]:dict(id=ids[0])})
        with patch.object(c.h,'api',side_effect=api):
            result=c.get_entities(['Q1','Q2','Q3','Q4'],True,props='labels')
        self.assertEqual(set(result),{'Q1','Q2','Q3','Q4'})
        self.assertEqual([len(x) for x in calls],[4,2,1,1,2,1,1])

    def test_country_requests_only_required_flag_properties(self):
        requested=[]
        def api(parameters,fetch):
            requested.append(parameters)
            return dict(claims={parameters['property']:[]})
        with patch.object(c.h,'api',side_effect=api):
            result=c.flag_properties(dict(id='Q1',labels={}),True)
        self.assertEqual([x['property'] for x in requested],['P297','P576','P41'])
        self.assertEqual(set(result['claims']),{'P297','P576','P41'})

    def test_date_range_disambiguates_without_player_override(self):
        self.assertEqual(c.choose_country('Estonia\nSoviet Union (1944–1975)',COUNTRIES,1955)[0],'USSR')

    def test_before_after_periods(self):
        text='Soviet Union (until 1991)\nLatvia (from 1991)'
        self.assertEqual(c.choose_country(text,COUNTRIES,1960)[0],'USSR')
        self.assertEqual(c.choose_country(text,COUNTRIES,1992)[0],'Latvia')
        self.assertIsNone(c.choose_country(text,COUNTRIES,1991)[0])

    def test_single_country(self):
        self.assertEqual(c.choose_country('Cuba',COUNTRIES,1922)[0],'Cuba')

    def test_unresolved_earlier_line_does_not_block_clear_later_period(self):
        text='Russian Empire → Soviet Russia (before 1921)\nCuba (after 1924)'
        self.assertEqual(c.choose_country(text,COUNTRIES,1930)[0],'Cuba')
        self.assertIsNone(c.choose_country(text,COUNTRIES,1910)[0])
        self.assertIsNone(c.choose_country(text,COUNTRIES,1923)[0])

    def test_stateless_interval_does_not_poison_other_periods(self):
        text='Soviet Union (until 1977)\nStateless (1977–1979)\nLatvia (from 1979)'
        self.assertEqual(c.choose_country(text,COUNTRIES,1972)[0],'USSR')
        self.assertIsNone(c.choose_country(text,COUNTRIES,1978)[0])
        self.assertEqual(c.choose_country(text,COUNTRIES,1985)[0],'Latvia')

    def test_unknown_country_not_ignored(self):
        self.assertIsNone(c.choose_country('Cuba\nFrance',COUNTRIES,1922)[0])

    def test_undated_multiple_countries_remain_held(self):
        self.assertIsNone(c.choose_country('Estonia\nSoviet Union',COUNTRIES,1955)[0])

    def test_unparsed_date_not_treated_as_undated(self):
        self.assertIsNone(c.choose_country('Soviet Union (1944–75)',COUNTRIES,1930)[0])

    def test_country_field_only_not_birthplace(self):
        parser=c.CountryCell()
        parser.feed('<table class="infobox biography"><tr><th>Born</th><td>Latvia</td></tr><tr><th>Country</th><td><ul><li>Soviet Union (until 1991)</li><li>Latvia (from 1991)</li></ul></td></tr></table>')
        self.assertEqual(len(parser.fields),1)
        self.assertEqual(c.choose_country(parser.fields[0],COUNTRIES,1960)[0],'USSR')

    def test_embedded_styles_not_country_text(self):
        parser=c.CountryCell()
        parser.feed('<table class="infobox"><tr><th>Country</th><td><style>.plainlist li {margin:0}</style><ul><li>Soviet Union (until 1991)</li><li>Latvia (from 1991)</li></ul></td></tr></table>')
        self.assertNotIn('margin',parser.fields[0])
        self.assertEqual(c.choose_country(parser.fields[0],COUNTRIES,1965)[0],'USSR')

    def test_exact_country_label_preferred_to_other_country_alias(self):
        countries={'NL':dict(labels=dict(en=dict(value='Netherlands'))),
                   'Kingdom':dict(labels=dict(en=dict(value='Kingdom of the Netherlands')),aliases=dict(en=[dict(value='Netherlands')]))}
        self.assertEqual(c.choose_country('Netherlands',countries,1937)[0],'NL')


if __name__=='__main__':unittest.main()
