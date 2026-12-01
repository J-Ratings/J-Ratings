"""Consistent German display flags. Does not infer German nationality from names."""
GERMAN_FLAGS={'de','wd-q43287','wd-q27306','wd-q153015','wd-q16957'}

def german_display(fact,year):
    flag=fact.get('flag','')
    if flag not in GERMAN_FLAGS:return fact
    if year<1871 and (flag=='wd-q27306' or fact.get('original_german_flag')=='wd-q27306'):
        target,label='wd-q27306','Kingdom of Prussia'
    elif flag=='wd-q16957' and 1949<=year<=1990:
        target,label='wd-q16957','East Germany'
    elif 1871<=year<=1918:
        target,label='wd-q43287','German Empire'
    else:
        # Deliberate simplified display before unification and during 1933-45.
        # Never extend the Empire before 1871 or use Nazi-era symbols.
        target,label='de','Germany'
    return {**fact,'flag':target,'country_label':label}
