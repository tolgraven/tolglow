// The document can be visible in a background window. Keep each signal
// independent so a scroll or focus event cannot reopen another closed gate.
export class PreviewActivity {
  constructor(canvas, changed, doc = document, win = window) {
    this.focused = doc.hasFocus(); this.visibleDocument = !doc.hidden;
    this.externalOwners = new Set(); this.inViewport = false; this.pageActive = true; this.active = false;
    this.abort = new AbortController();
    const signal = this.abort.signal;
    this.publish = active => canvas.dispatchEvent?.(new CustomEvent('tolglow-preview-activity', {detail: active}));
    const refresh = () => {
      const roomWindow = this.externalOwners.has('room-window');
      const visibleCanvas = this.inViewport && this.visibleDocument && (this.focused || roomWindow);
      const externalOutput = this.externalOwners.size > (roomWindow ? 1 : 0);
      const active = this.pageActive && (visibleCanvas || externalOutput);
      if (active === this.active) return;
      this.active = active;
      // The Studio leases server-side fields on exactly the same gates as the GPU.
      this.publish(active);
      changed(active);
    };
    this.inheritLeases = ({externalOwners, pageActive}) => {
      if (signal.aborted) return;
      this.externalOwners = new Set(externalOwners);
      this.pageActive = pageActive;
      refresh();
    };
    canvas.addEventListener?.('tolglow-preview-external', event => {
      if (event.detail && typeof event.detail === 'object') {
        const {owner, active} = event.detail;
        if (active) this.externalOwners.add(owner); else this.externalOwners.delete(owner);
      } else if (event.detail === true) this.externalOwners.add('pip');
      else this.externalOwners.delete('pip');
      refresh();
    }, {signal});
    const focus = value => {this.focused = value; refresh();};
    win.addEventListener('focus', () => focus(true), {signal});
    win.addEventListener('blur', () => focus(false), {signal});
    doc.addEventListener('visibilitychange', () => {this.visibleDocument = !doc.hidden; refresh();}, {signal});
    win.addEventListener('pagehide', () => {this.pageActive = false; refresh();}, {signal});
    win.addEventListener('pageshow', () => {
      this.pageActive = true; this.visibleDocument = !doc.hidden; this.focused = doc.hasFocus(); refresh();
    }, {signal});
    this.observer = new win.IntersectionObserver(entries => {
      const entry = entries.at(-1);
      if (!entry || signal.aborted) return;
      this.inViewport = entry.isIntersecting && entry.intersectionRatio > 0;
      refresh();
    }, {threshold: [0, Number.EPSILON]});
    this.observer.observe(canvas);
  }
  dispose() {
    if (this.abort.signal.aborted) return;
    this.abort.abort();
    this.observer.disconnect();
    if (this.active) {
      this.active = false;
      this.publish(false);
    }
  }
}
