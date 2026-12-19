"""Back up the local public export and refresh the verified compact baseline."""
import os
import shutil
import sys
import tempfile
from pathlib import Path

import bundle
import update

work = update.ROOT/update.BASE/'rebuilds/reviewed_november_adb6eb51'
site = update.ROOT/update.DATA
checkpoint = update.ROOT/update.BASE/'Elo/checkpoint_latest_chess.rds'
backup = work/'previous_site'

def backup_site():
    if backup.exists():
        if not (backup/'complete').exists():
            raise RuntimeError('Incomplete site backup')
        return
    work.mkdir(parents=True,exist_ok=True)
    with tempfile.TemporaryDirectory(dir=work) as tmp:
        stage = Path(tmp)/'backup'
        shutil.copytree(site,stage)
        shutil.copy2(bundle.BUNDLE,stage/'chess-seed.enc')
        (stage/'complete').touch()
        stage.rename(backup)

def refresh():
    if not (backup/'complete').exists() or not (work/'installed.rds').exists():
        raise RuntimeError('Install the reviewed ratings first')
    if update.digest(checkpoint)!=update.digest(work/'outputs'/checkpoint.name):
        raise RuntimeError('Installed checkpoint differs from reviewed output')
    if update.read(site/'classical/meta.json')['updated_to']!='2026-11-30':
        raise RuntimeError('Website month mismatch')
    trials=update.WORK
    current=trials/'seed'
    with tempfile.TemporaryDirectory(dir=trials) as temp:
        temp=Path(temp)
        update.WORK=temp
        try:
            update.seed()
        finally:
            update.WORK=trials
        seed=temp/'seed'
        summary=update.read(seed/'baseline.json')
        expected={'classical':1244710,'rapid':80689,'blitz':64354,'freestyle':1509}
        if summary['month']!='2026-11' or {k:v['rows'] for k,v in summary['pools'].items()}!=expected:
            raise RuntimeError('Rebuilt seed has unexpected counts or month')
        bundle.pack(seed,temp/'verified.enc')
        old=work/('prior_seed_'+temp.name)
        if current.exists():
            current.rename(old)
        try:
            seed.rename(current)
            os.replace(temp/'verified.enc',bundle.BUNDLE)
        except Exception:
            if current.exists():
                current.rename(seed)
            if old.exists():
                old.rename(current)
            raise
        print('Encrypted November seed and website verified together.')

def check():
    with tempfile.TemporaryDirectory(dir=update.WORK) as temp:
        bundle.restore(bundle.BUNDLE,Path(temp)/'verified')

if __name__=='__main__':
    {'backup':backup_site,'refresh':refresh,'check':check}[sys.argv[1]]()
