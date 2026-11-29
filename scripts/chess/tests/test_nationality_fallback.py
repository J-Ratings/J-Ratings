import importlib.util
from pathlib import Path
import unittest

spec=importlib.util.spec_from_file_location('nationality',Path(__file__).resolve().parents[1]/'apply_cached_nationalities.py')
n=importlib.util.module_from_spec(spec);spec.loader.exec_module(n)


class DocumentedNationality(unittest.TestCase):
    def test_explicit_biographical_nationality(self):
        found,status=n.nationality_from_html('<p><b>A Person</b> (1827–1901) was an English vicar and amateur chess master.</p>')
        self.assertEqual((found['country_label'],found['flag']),('England','gb-eng'))

    def test_mixed_nationality_held(self):
        found,_=n.nationality_from_html('<p><b>A Person</b> was a Russian and French chess player.</p>')
        self.assertIsNone(found)

    def test_birthplace_not_used_as_nationality(self):
        for description in ('German-born British','Polish-born','Russian-American'):
            self.assertIsNone(n.nationality_from_html(f'<p><b>A Person</b> was a {description} chess player.</p>')[0])
        self.assertIsNone(n.nationality_from_html('<p><b>A Person</b> was a chess player born in France.</p>')[0])

    def test_infobox_birthplace_and_style_ignored(self):
        html='<table><tr><td><b>France</b> was a French chess player</td></tr></table><style>British chess</style><p><b>A Person</b> was a German chess master.</p>'
        self.assertEqual(n.nationality_from_html(html)[0]['flag'],'de')

    def test_later_person_not_confused_with_subject(self):
        html='<p><b>A Person</b> was a chess player.</p><p><b>Another Person</b> was a French chess master.</p>'
        self.assertIsNone(n.nationality_from_html(html)[0])

    def test_adjective_after_chess_does_not_affect_choice(self):
        found,_=n.nationality_from_html('<p><b>A Person</b> was a British chess player who later taught French students.</p>')
        self.assertEqual(found['flag'],'gb')


if __name__=='__main__':unittest.main()
