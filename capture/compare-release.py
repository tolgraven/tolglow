import hashlib
import json
from pathlib import Path
import sys
import tarfile

from PIL import Image, ImageChops

previous, final = map(Path, sys.argv[1:])


def files(path):
    with tarfile.open(path / 'final-assets.tar.gz', 'r:gz') as archive:
        return {member.name: hashlib.sha256(archive.extractfile(member).read()).hexdigest()
                for member in archive.getmembers() if member.isfile()}


def browser_frames(data):
    motion = data['checks']['midMove']
    return [*motion['rising'], motion['handoff'], *motion['response']]


old = json.loads((previous / 'final-report.json').read_text())
new = json.loads((final / 'final-report.json').read_text())
assert old['revision'] == 'c1a37881582635d2bb6d72f658261fc327c6d4cb'
assert new['revision'] == '3873f83b8c2791d4170fc69274e7767b66eca5bd'
frames = list(zip(browser_frames(old), browser_frames(new), strict=True))
assert len(frames) == 141
for left, right in frames:
    for key in ('timeMs', 'beat', 'level', 'velocity', 'current', 'resolved', 'artdmx'):
        assert left[key] == right[key], (key, left[key], right[key])
old_files = files(previous)
new_files = files(final)
assert old_files.keys() == new_files.keys()
changed_files = sorted(name for name, digest in old_files.items() if new_files[name] != digest)
desktop = ['moving-before', 'moving-draft', 'moving-saved', 'motion-1', 'motion-2', 'motion-3',
           'repl-updated', 'invalid', 'stepped-instant']
unchanged_pixels = []
changed_pixels = []
for name in desktop:
    with Image.open(previous / f'final-{name}.png') as left, Image.open(final / f'final-{name}.png') as right:
        if left.size == right.size and not ImageChops.difference(left.convert('RGB'), right.convert('RGB')).getbbox():
            unchanged_pixels.append(name)
        else:
            changed_pixels.append(name)

print(json.dumps({'previousRevision': old['revision'], 'finalRevision': new['revision'],
                  'identicalArtDMXDatagrams': len(frames), 'changedReleaseFiles': changed_files,
                  'identicalDesktopScreenshots': unchanged_pixels, 'differentDesktopScreenshots': changed_pixels}, indent=2))
