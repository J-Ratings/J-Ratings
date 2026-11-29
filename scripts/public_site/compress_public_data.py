"""Lossless delivery compression, confined to generated public builds."""
from concurrent.futures import ThreadPoolExecutor
import gzip
from pathlib import Path
import re
import shutil


def compress_public_data(root,repo):
    root=Path(root).resolve();repo=Path(repo).resolve()
    if root.parent!=repo or not root.name.startswith('_public_site'):
        raise ValueError('Compression is restricted to generated public-site directories')
    shutil.copy2(repo/'public-data.js',root/'public-data.js')
    vendor=Path('site/vendor/fflate-0.8.2')
    (root/vendor).mkdir(parents=True,exist_ok=True)
    for name in ('fflate.js','LICENSE'):shutil.copy2(repo/vendor/name,root/vendor/name)
    files=[p for p in root.rglob('*.json') if p.parent.name in ('games','history') and 'data' in p.relative_to(root).parts]
    def pack(file):
        raw=file.read_bytes();packed=gzip.compress(raw,compresslevel=6,mtime=0)
        if gzip.decompress(packed)!=raw:raise RuntimeError(f'Compression round-trip failed: {file}')
        file.with_suffix('.json.gz').write_bytes(packed)
        file.unlink()
        return len(raw),len(packed)
    before=after=0
    with ThreadPoolExecutor(max_workers=8) as workers:
        for raw,packed in workers.map(pack,files):before+=raw;after+=packed
    for file in root.rglob('*.html'):
        text=file.read_text(encoding='utf-8')
        if 'id="jr-compressed-data"' in text:continue
        prefix='../'*len(file.parent.relative_to(root).parts)
        scripts=f'<script src="{prefix}{vendor.as_posix()}/fflate.js"></script><script id="jr-compressed-data" src="{prefix}public-data.js"></script>'
        text=re.sub(r'(<head\b[^>]*>)',lambda m:m[1]+'\n'+scripts,text,count=1,flags=re.I)
        file.write_text(text,encoding='utf-8')
    size=sum(p.stat().st_size for p in root.rglob('*') if p.is_file())
    print(f'Lossless public data: {len(files)} files, {before/1024**2:.1f} -> {after/1024**2:.1f} MiB; complete site {size/1024**2:.1f} MiB.',flush=True)
    if size>=1_000_000_000:raise RuntimeError('Public build exceeds GitHub Pages 1 GB limit')


if __name__=='__main__':
    repo=Path(__file__).resolve().parents[2]
    compress_public_data(repo/'_public_site',repo)
