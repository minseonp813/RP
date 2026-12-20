"""Save the reviewed Figure 8 and matching text to the current Overleaf project."""

import hashlib
import json
import os
from pathlib import Path
import tempfile

AUDIT = Path(__file__).resolve().parent
PROJECT = Path('/Users/minseonp/Library/CloudStorage/Dropbox/OverleafGit/Group Decision')
BUILD = Path('/private/tmp/rp_figure8_single_panel_build')
before = json.loads((AUDIT / 'save_guard_sha256.json').read_text())
for name in ('section7_v2.tex',):
    target = PROJECT / name
    current = hashlib.sha256(target.read_bytes()).hexdigest()
    reviewed = hashlib.sha256((BUILD / name).read_bytes()).hexdigest()
    assert current in (before[str(target)], reviewed), name

files = ['section7_v2.tex', 'figures_2025/section7/alpha_alignment_joint.pdf']
files += [f'main_v3.{suffix}' for suffix in ('pdf', 'aux', 'out', 'bcf', 'bbl', 'log')]
for name in files:
    assert (BUILD / name).is_file(), name
written = {}
for name in files:
    target = PROJECT / name
    data = (BUILD / name).read_bytes()
    with tempfile.NamedTemporaryFile(dir=target.parent,
                                     prefix=f'.{target.name}.', delete=False) as stream:
        stream.write(data)
        temporary = Path(stream.name)
    temporary.chmod(0o644)
    os.replace(temporary, target)
    digest = hashlib.sha256(data).hexdigest()
    assert hashlib.sha256(target.read_bytes()).hexdigest() == digest
    written[name] = digest
(AUDIT / 'published_sha256.json').write_text(json.dumps(written, indent=2) + '\n')
print('Saved the single-panel Figure 8, exact Figure 4(a) marker correspondence, matching text, and recompiled draft.')
