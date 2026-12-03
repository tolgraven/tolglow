// Transferred frames carry show identity, not merely a render revision. An old
// show must never flash back onto the canvas after a restore/restart.
export const showIdentity = snapshot => JSON.stringify([snapshot?.['runtime-id'] ?? null, snapshot?.['show-id'] ?? null, snapshot?.epoch ?? null]);
export function presentFrame(message, identity, lastFrame, present) {
  try {
    if (message.frameId <= lastFrame || showIdentity({'runtime-id': message.runtimeId, 'show-id': message.showId, epoch: message.epoch}) !== identity) return false;
    present(message.bitmap); return true;
  } finally {message.bitmap.close();}
}

// Delay page video capture and report callbacks until the second animation
// frame. The first can still see the previous image. A starved page can hold
// a newer image, so these reports cannot identify the compositor's pixels.
export class CommittedFrames {
  constructor(read, host = globalThis, limit = 240) {
    this.read = read; this.host = host; this.limit = limit;
    this.reported = []; this.committed = []; this.frame = null;
  }
  add(report) {
    if (this.reported.push(report) > this.limit) this.reported.shift();
    this.frame ??= this.host.requestAnimationFrame(() => this.step());
  }
  step() {
    const ready = this.committed; this.committed = this.reported; this.reported = [];
    this.frame = this.committed.length ? this.host.requestAnimationFrame(() => this.step()) : null;
    if (ready.length) this.read(ready);
  }
  clear() {
    if (this.frame !== null) this.host.cancelAnimationFrame(this.frame);
    this.frame = null; this.reported = []; this.committed = [];
  }
}
