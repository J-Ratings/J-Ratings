import calendar_series as s
s.series=['urs/chigorin','hun/asztalos','urs/keres','usa/lonepine','pol/polanica','yu/bosna','benelux/ned','sui/biel']
s.cycles=[]
paths=[x for x in s.paths() if not ('ned-' in x and not any(str(y) in x for y in range(1970,1996))) and not any(t in x for t in ('rapid','blitz','playoff'))]
s.run(paths)

