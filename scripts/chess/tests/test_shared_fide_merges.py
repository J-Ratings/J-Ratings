import copy
import sys
from pathlib import Path
import unittest
sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
from prepare_shared_fide_draft import merge_policy


class SharedFideMerges(unittest.TestCase):
    def test_shared_ids_merge_aliases_but_not_other_ids(self):
        rows=[dict(name=n,canonical_name=n,player_id=pid,fide_id=fid)
              for n,pid,fid in [('Carlsen, Magnus','a','1503014'),('MagnusCarlsen','b','1503014'),
                                ('Other','c','999'),('Another alias','a','1503014')]]
        policy=dict(identities=rows);before=copy.deepcopy(policy)
        merged,groups=merge_policy(policy)
        self.assertEqual(policy,before)
        self.assertEqual(len(groups),1)
        self.assertEqual(groups[0]['target_name'],'Carlsen, Magnus')
        self.assertEqual(len({r['player_id'] for r in merged['identities'] if r['fide_id']=='1503014'}),1)
        self.assertEqual(merged['identities'][2]['player_id'],'c')
        self.assertEqual(merge_policy(merged)[1],[])

    def test_clean_spelling_preferred_over_backtick(self):
        rows=[dict(name=n,canonical_name=n,player_id=str(i),fide_id='36083534')
              for i,n in enumerate(('Maurizzi, MarcAndria','Maurizzi, Marc`Andria'))]
        _,groups=merge_policy(dict(identities=rows),{'Maurizzi, Marc`Andria':1000})
        self.assertEqual(groups[0]['target_name'],'Maurizzi, MarcAndria')


if __name__=='__main__':unittest.main()
