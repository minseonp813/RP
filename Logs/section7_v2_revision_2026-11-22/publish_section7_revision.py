"""Save the reviewed Section 7 revision to the user-specified Overleaf project."""

import hashlib
import json
import os
from pathlib import Path
import tempfile

AUDIT = Path(__file__).resolve().parent
BUILD = Path('/private/tmp/rp_section7_v2_revision/build')
MANIFEST = json.loads((AUDIT / 'manifest.json').read_text())
PROJECT = Path(MANIFEST['project'])

for name, expected in MANIFEST['before_sha256'].items():
    assert hashlib.sha256((PROJECT / name).read_bytes()).hexdigest() == expected, name

before = (PROJECT / 'main_v3.tex').read_text()
start = before.index(r'\section{Theory Appendix: Rationality-Weighted Deliberation}')
end = before.index(r'\section{Experimental Instructions}', start)
expected_main = before[:start] + r'\input{section7_v2_appendix}' + '\n\n' + before[end:]
assert (BUILD / 'main_v3.tex').read_text() == expected_main

sources = ['section7_v2.tex', 'main_v3.tex', *MANIFEST['new_files']]
for name in MANIFEST['new_files']:
    assert not (PROJECT / name).exists(), f'Destination already exists: {name}'
outputs = [f'main_v3.{suffix}' for suffix in
           ('aux', 'out', 'bcf', 'bbl', 'blg', 'run.xml', 'log', 'pdf')]
for name in [*sources, *outputs]:
    assert (BUILD / name).is_file(), name

written = {}
for name in [*sources, *outputs]:
    target = PROJECT / name
    data = (BUILD / name).read_bytes()
    with tempfile.NamedTemporaryFile(dir=target.parent,
                                     prefix=f'.{target.name}.', delete=False) as stream:
        stream.write(data)
        temporary = Path(stream.name)
    temporary.chmod(0o644)
    os.replace(temporary, target)
    digest = hashlib.sha256(data).hexdigest()
    assert hashlib.sha256(target.read_bytes()).hexdigest() == digest, name
    written[name] = digest

for name in ('intro_v2.tex', 'section7.tex'):
    assert hashlib.sha256((PROJECT / name).read_bytes()).hexdigest() == MANIFEST['before_sha256'][name]
(AUDIT / 'published_sha256.json').write_text(json.dumps(written, indent=2) + '\n')
print('Saved the reviewed Section 7, matching appendix and four exhibit assets; refreshed the compiled manuscript.')
