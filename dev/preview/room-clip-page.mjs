// Browser entry for dev/preview/room-clip.mjs (#840): renders one clip of a
// passage's committed frames with room-clip/3 and returns PNG frames. With no
// passage given it uses the synthetic dense rig at 120 BPM.
import {ClipRenderer} from '../../js/preview/clip.js';
import {denseRig, denseOutput} from './dense-scene.mjs';

async function png(width, height, rgba) {
  const canvas = new OffscreenCanvas(width, height);
  canvas.getContext('2d').putImageData(new ImageData(new Uint8ClampedArray(rgba), width, height), 0, 0);
  const bytes = new Uint8Array(await (await canvas.convertToBlob({type: 'image/png'})).arrayBuffer());
  let text = ''; for (const b of bytes) text += String.fromCharCode(b);
  return btoa(text);
}

/** A synthetic passage: one committed frame every 25 ms at 120 BPM. */
function syntheticPassage(fixtures, bars, beatsPerBar) {
  const rig = denseRig(fixtures), count = bars * beatsPerBar * 20 + 1;
  return Array.from({length: count}, (_, n) => ({beat: n / 20, snapshot: {'show-id': 'clip-bench', epoch: 1, revision: 1,
    'frame-number': n, 'time-ms': n * 25, rig, output: {values: denseOutput(rig, n * .025, true)}}}));
}

window.renderClip = async ({passage, fixtures = 32, window: clipWindow, options = {}}) => {
  const beatsPerBar = options.beatsPerBar ?? 4;
  const frames = passage || syntheticPassage(fixtures, clipWindow.fromBar + clipWindow.bars, beatsPerBar);
  const clip = new ClipRenderer(options), images = [];
  try {
    const manifest = await clip.render(frames, clipWindow, async (i, rgba) => {images[i] = await png(clip.width, clip.height, rgba);});
    return {manifest, images, deviceRenderer: clip.engine.deviceRenderer};
  } finally { clip.dispose(); }
};
window.clipReady = true;
