import base64
import hashlib
import json
from pathlib import Path
import re
from zipfile import ZIP_DEFLATED, ZipFile

from PIL import Image

root = Path(__file__).parent
baseline = json.loads((root / 'baseline-report.json').read_text())
final = json.loads((root / 'final-report.json').read_text())
revision = (root / 'final-sha').read_text().strip()
assert final['revision'] == revision
assert baseline['revision'] == '8c3370ece46042e45d7c97b9608cfde4add3bd66'
for run in (baseline, final):
    assert 'failure' not in run and 'rejectedCommand' not in run
    for key in ('pageErrors', 'consoleErrors', 'requestErrors'):
        assert not run[key]
    assert '/api/state/stream' in run['websocket']
assert final['checks']['refusals']['commandCount'] == 0
assert final['checks']['replUpdates']['staleCommandsPosted'] == 0
assert final['checks']['steppedCleared']['stored']['envelope'] == {}
assert final['checks']['steppedCleared']['stored']['quantize'] == 'integer'
assert '1.234567890123456789M' in final['checks']['taggedDecimal']['ownerEdn']
assert '1.234567890123456789M' in final['checks']['taggedDecimal']['posted']['decodedEdn']
assert ':cue-id "ember-string"' in final['checks']['taggedDecimal']['posted']['decodedEdn']
assert ':cue-id "ember-string"' in final['checks']['taggedDecimal']['ownerEdn']


def samples(report):
    trace = report['checks']['midMove']
    assert trace['before']['frame'] == trace['rising'][-1]['frame']
    return [*trace['rising'], trace['handoff'], *trace['response']]


base_frames, final_frames = samples(baseline), samples(final)
assert len(base_frames) == len(final_frames) == 141
identical_packets = 0
for control, recorded in zip(base_frames, final_frames, strict=True):
    for key in ('timeMs', 'beat', 'level', 'velocity', 'current', 'resolved', 'dimmer'):
        assert control[key] == recorded[key], (key, control[key], recorded[key])
    old = base64.b64decode(control['artdmx'])
    new = base64.b64decode(recorded['artdmx'])
    assert old[:12] + old[13:] == new[:12] + new[13:]
    if old == new:
        identical_packets += 1
assert (root / 'release-final.log').read_text().count('0 warnings') == 2


def test_counts(log):
    summary = re.search(r'Ran (\d+) tests containing (\d+) assertions\.\n0 failures, 0 errors\.',
                        (root / log).read_text())
    assert summary, log
    assert int(summary[1]) > 0
    return {'tests': int(summary[1]), 'assertions': int(summary[2])}


media = ['envelope-before.png', 'envelope-after.png', 'envelope-repl-update.png', 'envelope-stepped.png',
         'envelope-narrow.png', 'envelope-narrow-reduced.png', 'envelope-mid-move.gif']
artifacts = {}
for name in media:
    path = root / name
    with Image.open(path) as image:
        image.verify()
    with Image.open(path) as image:
        artifacts[name] = {'width': image.width, 'height': image.height, 'frames': getattr(image, 'n_frames', 1),
                           'bytes': path.stat().st_size, 'sha256': hashlib.sha256(path.read_bytes()).hexdigest()}
assert artifacts['envelope-mid-move.gif']['frames'] == 6
handoff = final['checks']['midMove']['handoff']
narrow_run = json.loads((root / 'narrow-centered-report.json').read_text())
assert 'failure' not in narrow_run
narrow = final['checks']['narrow'] if 'scrolledByHarness' in final['checks']['narrow'] else narrow_run['checks']['narrow']
if revision == '3873f83b8c2791d4170fc69274e7767b66eca5bd':
    assert narrow_run['revision'] == 'c1a37881582635d2bb6d72f658261fc327c6d4cb'
    assert not narrow['scrolledByHarness']
    assert not narrow_run['checks']['narrow']['reducedBeforeScroll']['activeFieldHit']
    assert narrow['reduced']['activeFieldControls']['bottom'] <= narrow['reduced']['navTop'] - 8
else:
    assert narrow_run['revision'] == revision
assert narrow['full']['activeFieldHit'] and narrow['reduced']['activeFieldHit']
assert narrow['full']['activeField'] == narrow['reduced']['activeField'] == 'Attack'
manifest = {
    'baselineRevision': baseline['revision'], 'finalRevision': revision,
    'pairedAfterglowRevision': 'b80b3452fd36fa34712bffc4abcf3521f6c6c5ee',
    'chromium': final['browser'], 'studioSuite': test_counts('studio-tests-final.log'),
    'focusedKnobsSuite': test_counts('studio-tests-focused.log'),
    'handoff': {key: handoff[key] for key in ('timeMs', 'beat', 'level', 'velocity', 'current', 'dimmer')},
    'identicalArtDMXPayloads': len(final_frames), 'identicalArtDMXDatagrams': identical_packets,
    'narrowViewport': {
        'full': narrow['full']['viewport'], 'reduced': narrow['reduced']['viewport'],
        'focusedField': narrow['reduced']['activeField'], 'fieldRows': narrow['reduced']['editor']['fieldRows'],
        'fieldHitBeforeScroll': narrow['reducedBeforeScroll']['activeFieldHit'],
        'fieldHitAfterScroll': narrow['reduced']['activeFieldHit'],
        'scrolledByHarness': narrow.get('scrolledByHarness', True),
        'fieldBottom': narrow['reduced']['activeFieldControls']['bottom'],
        'navTop': narrow['reduced'].get('navTop'),
        'minimumControlWidth': min(control['width'] for control in narrow['reduced']['controls']),
        'minimumControlHeight': min(control['height'] for control in narrow['reduced']['controls']),
    },
    'media': artifacts,
}
(root / 'MANIFEST.json').write_text(json.dumps(manifest, indent=2) + '\n')
files = ['README.md', 'MANIFEST.json', 'host.clj', 'run-host.sh', 'browser-check.cjs', 'render-media.py', 'replay.sh',
         'verify-artifacts.py', 'baseline-report.json', 'final-report.json', 'baseline-assets.sha256',
         'final-assets.sha256', 'release-baseline.log', 'release-final.log', 'studio-tests-final.log',
         'studio-tests-focused.log', 'baseline-host.log', 'final-host.log', 'final-sha',
         'narrow-centered-report.json', 'narrow-centered-host.log']
if (root / 'release-comparison.json').is_file():
    manifest['releaseComparison'] = json.loads((root / 'release-comparison.json').read_text())
    (root / 'MANIFEST.json').write_text(json.dumps(manifest, indent=2) + '\n')
    files.extend(['compare-release.py', 'release-comparison.json'])
raw_shots = ['final-moving-before.png', 'final-moving-draft.png', 'final-moving-saved.png', 'final-motion-1.png',
             'final-motion-2.png', 'final-motion-3.png', 'final-invalid.png', 'baseline-moving-saved.png', 'narrow-before-scroll.png']
with ZipFile(root / 'tolglow-967-studio-capture.zip', 'w', compression=ZIP_DEFLATED) as bundle:
    for name in files + media + raw_shots:
        bundle.write(root / name, name)
print(json.dumps(manifest, indent=2))
