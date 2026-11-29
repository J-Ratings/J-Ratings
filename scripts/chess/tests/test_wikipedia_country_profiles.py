import importlib.util
from pathlib import Path
import unittest
import tempfile
from unittest.mock import patch
from urllib.parse import urlsplit,parse_qs

spec=importlib.util.spec_from_file_location('wiki',Path(__file__).resolve().parents[1]/'wikipedia_country_profiles.py')
w=importlib.util.module_from_spec(spec);spec.loader.exec_module(w)


class WikipediaProfiles(unittest.TestCase):
    def test_nested_flags_and_list_keep_country_periods(self):
        text='{{Infobox chess player\n|name=Player\n|country={{plainlist|\n* {{flag|Soviet Union}} (until 1991)\n* {{flagcountry|Russia}} (since 1991)\n}}\n|birth_date={{birth date|1951|5|23}}\n}}'
        fields=w.template_fields(text)
        self.assertEqual(w.country_text(fields['country']),'Soviet Union (until 1991)\nRussia (since 1991)')
        self.assertEqual(fields['birth_date'],'{{birth date|1951|5|23}}')

    def test_wikilink_pipes_not_field_boundaries(self):
        fields=w.template_fields('{{Infobox chess player|name=Player|country=[[United States|USA]]<br />[[Armenia]]|title=GM}}')
        self.assertEqual(w.country_text(fields['country']),'USA\nArmenia')

    def test_unknown_template_preserved_for_review(self):
        self.assertIn('{{mystery',w.country_text('{{mystery|Russia}}'))

    def test_citations_do_not_become_countries(self):
        self.assertEqual(w.country_text('{{flagicon|England}} England<ref>Source says France</ref>'),'England')

    def test_missing_infobox_not_guessed_from_prose(self):
        self.assertEqual(w.template_fields('Player was born in Russia. {{birth date|1951|5|23}}'),{})

    def test_birth_date_citation_years_do_not_block_matching(self):
        spec=importlib.util.spec_from_file_location('yearly',Path(__file__).resolve().parents[1]/'yearly_player_countries.py')
        y=importlib.util.module_from_spec(spec);spec.loader.exec_module(y)
        text='{{Infobox chess biography|name=Garry Kasparov|birth_date={{Birth date and age|1963|4|13}}<ref>{{cite news|date=2020|archive-date=2021}}</ref>|country=Russia}}'
        page=dict(title='Garry Kasparov',revisions=[dict(slots=dict(main={'*':text}))])
        target=dict(name='Kasparov, Garry',fide_ids=[],first_year=1977,last_year=2009)
        self.assertTrue(w.verified_page(page,target,[],None,y.h))

    def test_chess_biography_without_infobox(self):
        spec=importlib.util.spec_from_file_location('yearly',Path(__file__).resolve().parents[1]/'yearly_player_countries.py')
        y=importlib.util.module_from_spec(spec);spec.loader.exec_module(y)
        text="{{Use dmy dates|date=2026}}\n'''Wilfried Paulsen''' (31 July 1828 – 6 February 1901) was a German [[chess]] master.<ref>Published 2020</ref>"
        page=dict(title='Wilfried Paulsen',revisions=[dict(slots=dict(main={'*':text}))])
        target=dict(name='Paulsen, Wilfried',fide_ids=[],first_year=1877,last_year=1892)
        self.assertTrue(w.verified_page(page,target,[],None,y.h))
        target['last_year']=1920
        self.assertFalse(w.verified_page(page,target,[],None,y.h))

    def test_non_chess_namesake_not_accepted(self):
        self.assertEqual(w.lead_life_dates("'''Valentine Green''' (1739–1813) was an English engraver. Later he owned a chess set."),([],[]))

    def test_chess_hatnote_does_not_make_actor_a_chess_biography(self):
        spec=importlib.util.spec_from_file_location('yearly',Path(__file__).resolve().parents[1]/'yearly_player_countries.py')
        y=importlib.util.module_from_spec(spec);spec.loader.exec_module(y)
        text="{{About|the actor|the chess player|Aram Hakobyan (chess player)}}\n{{Infobox person|name=Aram Hakobyan|birth_date={{birth date|1979|8|15}}}}\n'''Aram Hakobyan''' is an actor."
        page=dict(title='Aram Hakobyan',revisions=[dict(slots=dict(main={'*':text}))])
        target=dict(name='Hakobyan, Aram',fide_ids=[],first_year=2015,last_year=2026)
        self.assertFalse(w.verified_page(page,target,[],None,y.h))

    def test_nested_birth_place_does_not_hide_life_dates(self):
        text="'''Alexander Beaufort Meek''' (July 17, 1814 ([[Columbia]]) – November 1, 1865 ([[Columbus]])) was an American lawyer and [[chess]] player."
        self.assertEqual(w.lead_life_dates(text),(['1814'],['1865']))

    def test_intro_text_drops_citations_and_later_paragraphs(self):
        text="{{Use dates|2026}}\n'''Wilfried Paulsen''' (1828–1901) was a German [[chess]] master.<ref>American newspaper, 2020</ref>\n\nHe met a French player."
        intro=w.biography_intro(text)
        self.assertIn('was a German chess master',intro)
        self.assertNotIn('French',intro);self.assertNotIn('American',intro)

    def test_titles_are_limited_and_not_numeric_identity_guesses(self):
        self.assertEqual(w.title_candidates('Adams, Michael',[]),['Michael Adams','Michael Adams (chess player)'])
        self.assertEqual(w.title_candidates('Sokolov, Andrei1',[]),[])

    def test_optional_middles_and_country_codes_not_required_in_titles(self):
        self.assertIn('Tigran Petrosian',w.title_candidates('Petrosian, Tigran V',[]))
        self.assertIn('Mikhail Botvinnik',w.title_candidates('Botvinnik, Mikhail URS',[]))
        self.assertNotIn('Mikhail URS Botvinnik',w.title_candidates('Botvinnik, Mikhail URS',[]))

    def test_transliteration_and_middle_initials(self):
        spec=importlib.util.spec_from_file_location('yearly',Path(__file__).resolve().parents[1]/'yearly_player_countries.py')
        y=importlib.util.module_from_spec(spec);spec.loader.exec_module(y)
        self.assertTrue(w.compatible_name('Wojtaszek, Radoslaw','Radosław Wojtaszek',y.h))
        self.assertTrue(w.compatible_name('Vaganian, Rafael A','Rafael Vaganian',y.h))
        self.assertTrue(w.compatible_name('Loewenthal, Johann','Johann Löwenthal',y.h))
        self.assertTrue(w.compatible_name('Huebner, Robert','Robert Hübner',y.h))

    def test_country_shorthand_and_ublist_templates(self):
        self.assertEqual(w.country_text('{{ENG}}'),'England')
        self.assertEqual(w.country_text('{{ublist|{{USA}}|{{UKR}}}}'),'United States\nUkraine')
        self.assertEqual(w.country_text('{{flagu|USSR}} → {{BLR}}'),'USSR → Belarus')
        self.assertEqual(w.country_text('{{BUL}}'),'Bulgaria')

    def test_batch_collection_and_resume_without_individual_requests(self):
        spec=importlib.util.spec_from_file_location('yearly',Path(__file__).resolve().parents[1]/'yearly_player_countries.py')
        y=importlib.util.module_from_spec(spec);spec.loader.exec_module(y)
        targets={f'Player, Name{chr(65+i)}':dict(name=f'Player, Name{chr(65+i)}',fide_ids=[],first_year=1980,last_year=2020) for i in range(26)}
        calls=[]
        def fetch(url,enabled):
            calls.append(url);query=parse_qs(urlsplit(url).query)
            self.assertEqual(query['action'],['query'])
            titles=query['titles'][0].split('|');self.assertLessEqual(len(titles),50)
            pages={}
            for title in titles:
                if '(' in title:continue
                ident=len(pages)+1
                pages[str(ident)]=dict(pageid=ident,title=title,revisions=[dict(revid=123,slots=dict(main={'*':'{{Infobox chess player|name='+title+'|country={{flag|Cuba}}|birth_date={{birth date|1960|1|1}}}}'}))])
            return dict(query=dict(pages=pages))
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);cache=root/'cache';cache.mkdir()
            with patch.object(y.h,'BASE',root),patch.object(y.h,'CACHE',cache),patch.object(y.h,'fetch_json',side_effect=fetch):
                results=w.collect(targets,{}, {},{}, {},lambda *a:(None,'unmatched'),y.h,y.c,True)
                self.assertEqual(len(calls),2)
                self.assertTrue(all(r.get('country_field')=='Cuba' for r in results.values()))
                w.collect(targets,{}, {},{}, {},lambda *a:(None,'unmatched'),y.h,y.c,True)
                self.assertEqual(len(calls),2)


if __name__=='__main__':unittest.main()
