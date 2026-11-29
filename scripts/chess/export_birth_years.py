"""Export birth years from already accepted FIDE/biography links; offline only."""
import re
import sqlite3

import yearly_player_countries as y
import wikipedia_country_profiles as w


def choose_birth(candidates,first,last):
    years={int(b) for b in candidates if b}
    if len(years)!=1:return None
    birth=next(iter(years))
    return birth if 5<=first-birth<=100 and last-birth<=110 else None


def apply_reviewed_genders(folder, reviewed):
    """Fill missing demographics only; leave ratings, identities and flags intact."""
    h=y.h
    filled=0
    for file in [folder/'players.json',folder/'era_starts.json',*sorted((folder/'snapshots').glob('*.json'))]:
        if not file.exists():continue
        payload=h.read(file)
        rows=payload if isinstance(payload,list) else payload.get('players',[])
        changed=False
        for player in rows:
            if not isinstance(player,dict):continue
            record=reviewed.get(player.get('name'),{})
            if not player.get('gender') and record.get('gender') in ('male','female'):
                player.update(gender=record['gender'],historical_gender_source=record['source'])
                changed=True
                filled+=file.name=='players.json'
        if changed:h.write(file,payload)
    return filled


def main():
    h=y.h
    reviewed=h.read(h.ROOT/'scripts/chess/reviewed_player_demographics.json')
    db_path=h.BASE/'cache/fide_ids/identity_index.sqlite'
    db=sqlite3.connect(db_path.resolve().as_uri()+'?mode=ro',uri=True) if db_path.exists() else None
    matched=h.read(h.OUT/'matched_players.json')
    profiles=h.read(y.OUT/'wikipedia_profiles.json')
    entities=y.load_entities();pages={}
    for file in h.CACHE.glob('*.json'):
        for page in h.read(file).get('query',{}).get('pages',{}).values():
            if page.get('revisions'):pages[page['title']]=page
    evidence={};summary={}
    for pool in y.POOLS:
        folder=h.ROOT/'Chess/data'/pool
        filled=apply_reviewed_genders(folder,reviewed)
        players=h.read(folder/'players.json');first={}
        for row in h.read(folder/'era_starts.json'):
            first[row['id']]=min(first.get(row['id'],9999),int(row['era']))
        output={};held=[]
        for player in players:
            candidates=set();sources=[]
            fid=player.get('fide_id')
            if db and fid:
                row=db.execute('SELECT birth FROM players WHERE id=?',(str(fid),)).fetchone()
                if row and row[0]:
                    candidates.add(int(row[0]));sources.append('https://ratings.fide.com/profile/'+str(fid))
            person=matched.get(player['name'],{})
            qid=person.get('wikidata_id');births=h.years(entities.get(qid,{}),'P569')
            if len(set(births))==1:
                candidates.add(births[0]);sources.append('https://www.wikidata.org/wiki/'+qid)
            profile=profiles.get(player['name'],{});page=pages.get(profile.get('title'))
            if page:
                raw=page['revisions'][0]['slots']['main']['*']
                field=w.template_fields(raw).get('birth_date','')
                field=re.sub(r'<ref\b[^>]*>.*?</ref>|<ref\b[^>]*/>','',field,flags=re.S|re.I)
                births=re.findall(r'\b(?:1[6-9]|20)\d{2}\b',field)
                if not births:births=w.lead_life_dates(raw)[0]
                if len(set(births))==1:
                    candidates.add(int(births[0]));sources.append(profile.get('source',''))
            last=int(player['last_game'][:4])
            review=reviewed.get(player['name'],{})
            # Explicitly reviewed identities supersede an automatic namesake
            # link. The career plausibility check below still applies.
            if review.get('birth_year'):
                candidates={review['birth_year']};sources=[review.get('birth_source',review['source'])]
            birth=choose_birth(candidates,first.get(player['id'],last),last)
            if birth:
                output[str(player['id'])]=birth
                evidence[player['id']]=dict(name=player['name'],birth_year=birth,sources=sources)
            elif candidates:held.append(dict(name=player['name'],candidate_years=sorted(candidates)))
        h.write(folder/'birth_years.json',output)
        summary[pool]=dict(players=len(players),birth_years=len(output),held=held)
        print(f'{pool}: birth years for {len(output)}/{len(players)} players; {len(held)} conflicting or implausible records held; {filled} missing gender fields filled.')
    h.write(y.OUT/'birth_year_evidence.json',evidence)
    h.write(y.OUT/'birth_year_summary.json',summary)
    if db:db.close()


if __name__=='__main__':main()
