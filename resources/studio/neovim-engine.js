// Actual Neovim WASM interop engine. Application state and publishing live in re-frame.
const namedKeys = { Backspace: 'BS', Enter: 'CR', Escape: 'Esc', Tab: 'Tab', ArrowUp: 'Up', ArrowDown: 'Down', ArrowLeft: 'Left', ArrowRight: 'Right', Delete: 'Del', Home: 'Home', End: 'End', PageUp: 'PageUp', PageDown: 'PageDown' };
const color = value => `#${Math.max(0, value).toString(16).padStart(6, '0')}`;
const closedMessage = 'The cue buffer is closed.';
// transport.js rejects every request with this once its worker is gone, for example
// after :qa! in the editor, before the caller has stopped the engine.
const sessionClosedMessage = 'Neovim session is closed';
// Neovim detaches buffer observers whenever it frees the buffer's text, including
// :edit!, :bdelete and :bunload. A buffer that is loaded again by the time the detach
// is handled was reloaded: observe it again and report its text as a change. Otherwise
// report the close, and observe the same numbered buffer again when it is reopened.
const observePinnedBuffer = `
  local buf = ...
  local api = vim.api
  local namespace = api.nvim_create_namespace('tolglow-cue-draft')
  -- The sign column is off, so a finding shows its message at the end of its line,
  -- also while typing: each finding belongs to the exact changedtick it was set for.
  vim.diagnostic.config({virtual_text=true, underline=true, signs=false, update_in_insert=true}, namespace)
  local attached = false
  local attach
  local function changed()
    vim.schedule(function()
      if api.nvim_buf_is_loaded(buf) then
        if vim.b[buf].tolglow_diagnostic_tick ~= api.nvim_buf_get_changedtick(buf) then
          vim.diagnostic.reset(namespace, buf)
        end
        vim.rpcnotify(1, 'tolglow_changed', buf)
      end
    end)
  end
  local function reopened()
    if not attached and attach() then changed() end
  end
  local function detached()
    attached = false
    vim.schedule(function()
      if api.nvim_buf_is_loaded(buf) then reopened()
      elseif not attached then vim.rpcnotify(1, 'tolglow_closed', buf) end
    end)
  end
  attach = function()
    if not attached and api.nvim_buf_is_loaded(buf) then
      attached = api.nvim_buf_attach(buf, false, {on_lines=changed, on_changedtick=changed, on_reload=changed, on_detach=detached})
    end
    return attached
  end
  api.nvim_create_autocmd({'BufReadPost', 'BufNewFile'}, {buffer=buf, callback=function() vim.schedule(reopened) end})
  return attach()
`;
const readPinnedBuffer = `
  local buf = ...
  local api = vim.api
  if not api.nvim_buf_is_loaded(buf) then return false end
  return {lines=api.nvim_buf_get_lines(buf, 0, -1, true), changedtick=api.nvim_buf_get_changedtick(buf)}
`;
const applyDraftDiagnostics = `
  local buf, tick, diagnostics = ...
  local api = vim.api
  if not api.nvim_buf_is_loaded(buf) or api.nvim_buf_get_changedtick(buf) ~= tick then return false end
  local namespace = api.nvim_create_namespace('tolglow-cue-draft')
  vim.diagnostic.set(namespace, buf, diagnostics)
  vim.b[buf].tolglow_diagnostic_tick = tick
  return true
`;
// The Easy profile: start and stay in insert mode with the keys every other
// editor uses. Esc still reaches normal mode; select mode makes typing
// replace a selection. Save and copy leave Neovim through rpcnotify.
const easyKeymap = String.raw`
local map, notify = vim.keymap.set, function(name, ...) vim.rpcnotify(1, name, ...) end
vim.opt.keymodel = 'startsel,stopsel'; vim.opt.selectmode = 'mouse,key'; vim.opt.selection = 'exclusive'
vim.opt.whichwrap:append('<,>,[,]'); vim.opt.backspace = 'indent,eol,start'
vim.api.nvim_create_autocmd('BufEnter', {callback = function()
  if vim.bo.modifiable and vim.bo.buftype == '' then vim.cmd('startinsert') end
end})
_G.TolglowCopy = function() notify('tolglow_copy', vim.fn.getreg('t')) end
local save = function() notify('tolglow_save') end
map({'n', 'i', 'v', 's'}, '<C-s>', save)
map('n', '<C-z>', 'u'); map('i', '<C-z>', '<C-o>u'); map({'v', 's'}, '<C-z>', '<Esc>u')
map('n', '<C-y>', '<C-r>'); map('i', '<C-y>', '<C-o><C-r>')
map('n', '<C-S-z>', '<C-r>'); map('i', '<C-S-z>', '<C-o><C-r>')
map({'n', 'i', 'v', 's'}, '<C-a>', '<Esc>gggH<C-o>G')
map('v', '<C-c>', '"ty<Cmd>lua TolglowCopy()<CR>gv'); map('s', '<C-c>', '<C-g>"ty<Cmd>lua TolglowCopy()<CR>gv<C-g>')
-- Without a selection, copy and cut do nothing: i_CTRL-C would leave insert
-- mode and i_CTRL-X would start completion.
map('i', '<C-c>', '<Nop>'); map('i', '<C-x>', '<Nop>')
map('v', '<C-x>', '"td<Cmd>lua TolglowCopy()<CR><Cmd>startinsert<CR>'); map('s', '<C-x>', '<C-g>"td<Cmd>lua TolglowCopy()<CR><Cmd>startinsert<CR>')
`;
// "My config": the operator's init.lua/init.vim from the host, one file, no
// plugin manager. The first error stops the file; Bruvbox is reapplied after.
const applyUserConfig = String.raw`
local kind, source = ...
local ok, err
if kind == 'lua' then
  local chunk, parse_error = (loadstring or load)(source, '=init.lua')
  if chunk then ok, err = pcall(chunk) else ok, err = false, parse_error end
else
  ok, err = pcall(vim.api.nvim_exec2, source, {})
end
pcall(vim.cmd, 'colorscheme bruvbox')
if ok then return '' end
return tostring(err)
`;
async function fetchUserConfig() {
  const response = await fetch('/api/editor/nvim-config', { headers: { Accept: 'application/json' } });
  if (!response.ok) {
    const message = await response.json().then(body => body?.message, () => null);
    throw new Error(message || `Could not read your Neovim config (${response.status})`);
  }
  return response.json();
}
// A config that waits for input (confirm(), getchar()) would hold start() forever.
const userConfigTimeoutMs = 10000;
export const keymaps = ['easy', 'default', 'custom'];
let codecPromise;
function loadCodec() {
  if (!codecPromise) codecPromise = new Promise((resolve, reject) => {
    const script = document.createElement('script'); script.src = '/studio/vendor/neovim/msgpackr.js'; script.onload = resolve; script.onerror = () => reject(new Error('Could not load Neovim MessagePack transport.')); document.head.append(script);
  });
  return codecPromise;
}
export class NeovimEngine {
  constructor(host, options = {}) {
    this.fileName = options.fileName || '/home/user/definition.edn'; this.fileType = typeof options.fileType === 'string' && /^[a-zA-Z0-9_.-]{1,40}$/.test(options.fileType) ? options.fileType : 'clojure'; this.host = host; this.onChange = options.onChange || (() => {}); this.onStatus = options.onStatus || (() => {}); this.onError = options.onError || (() => {}); this.stopped = false;
    this.pinBuffer = options.pinBuffer === true;
    this.keymap = keymaps.includes(options.keymap) ? options.keymap : 'default'; this.onSave = options.onSave || (() => {});
    this.changeSequence = 0;
  }
  async applyUserConfig() {
    // Someone who picked their own config wants Vim keys, so a failed or
    // missing file leaves stock Neovim plus whatever ran, never Easy.
    const startBuffer = await this.nvim.request('nvim_get_current_buf', []);
    let config;
    try { config = await fetchUserConfig(); } catch (error) { this.configError = `${error.message}; Neovim runs with stock settings.`; return; }
    let timer;
    const timeout = new Promise((_, reject) => { timer = setTimeout(() => reject(new Error(`${config.path} waited for input while starting, which the Studio editor can't answer. Pick another Keys profile.`)), userConfigTimeoutMs); });
    let error;
    try { error = await Promise.race([this.nvim.request('nvim_exec_lua', [applyUserConfig, [config.kind, config.source]]), timeout]); }
    catch (failure) { this.stop(); throw failure; }
    finally { clearTimeout(timer); }
    // An init that opens another buffer (`enew`, a dashboard) must not become the file Studio saves.
    await this.nvim.request('nvim_exec_lua', ['local buf = ...; if vim.api.nvim_buf_is_valid(buf) then vim.api.nvim_set_current_buf(buf) end', [startBuffer]]);
    if (error) this.configError = `${config.path}: ${error.split('\n')[0].replace(/[:.\s]+$/, '')}. The rest of the file was skipped; what ran before the error stays.`;
  }
  async start(source) {
    if (!window.crossOriginIsolated || typeof SharedArrayBuffer !== 'function') throw new Error('Neovim requires localhost or HTTPS and COOP/COEP isolation. The accessible editor remains available.');
    this.onStatus('Loading actual Neovim WebAssembly runtime (local assets)…');
    await loadCodec(); const { start } = await import('./vendor/neovim/transport.js');
    if (this.stopped) return;
    this.createScreen();
    this.nvim = start('/studio/vendor/neovim/studio-worker.js', events => this.redraw(events), text => { if (!this.ready) this.onStatus(text); }, code => this.onError(`Neovim exited (${code}).`), error => this.onError(error));
    await this.nvim.ready;
    const info = await this.nvim.request('nvim_get_api_info', []); this.nvim.registerTypes(info[1].types);
    await this.nvim.request('nvim_exec_lua', [`vim.opt.swapfile=false; vim.opt.backup=false; vim.opt.writebackup=false; vim.opt.number=true; vim.opt.mouse='a'; vim.opt.termguicolors=true; vim.opt.background='dark'; vim.opt.laststatus=2; vim.opt.signcolumn='no'; vim.opt.showmode=true; vim.opt.tabstop=2; vim.opt.shiftwidth=2; vim.opt.expandtab=true; vim.opt.wrap=true; vim.g.bruvbox_number_column='bg0_h'; vim.g.bruvbox_sign_column='bg0_h2'; vim.g.bruvbox_color_column='bg0_h2'; vim.g.bruvbox_fold_column='bg0_h2'; vim.g.bruvbox_vert_split='bg3'; vim.g.bruvbox_cursorline_bg='bg0_m'; vim.g.bruvbox_italic=1; vim.g.bruvbox_invert_selection=1; vim.g.bruvbox_underline_cursorline=0; vim.opt.runtimepath:prepend('/home/user/.config/nvim/wasm/bruvbox'); vim.cmd('syntax enable'); vim.cmd('colorscheme bruvbox')`, []]);
    const theme = await this.nvim.request('nvim_exec_lua', ["local normal=vim.api.nvim_get_hl(0,{name='Normal',link=false}); return {name=vim.g.colors_name,fg=normal.fg,bg=normal.bg}", []]);
    if (theme.name !== 'bruvbox' || theme.fg !== 0xf0e3ba || theme.bg !== 0x262525) {
      this.stop();
      throw new Error('The native Bruvbox colorscheme did not load correctly.');
    }
    // The operator's init runs where Neovim runs it: after defaults, before the
    // buffer loads, so its options and FileType autocmds apply to this file.
    if (this.keymap === 'custom') await this.applyUserConfig();
    // In our own group, created after the config, so `autocmd!` there can't drop it.
    await this.nvim.request('nvim_exec_lua', [`local group = vim.api.nvim_create_augroup('tolglow_engine', {clear=true}); if not (...) then vim.api.nvim_create_autocmd({'TextChanged','TextChangedI'}, {group=group, callback=function() vim.rpcnotify(1,'tolglow_changed') end}) end`, [this.pinBuffer]]);
    const bufferId = this.pinBuffer ? await this.nvim.request('nvim_get_current_buf', []) : 0;
    if (this.pinBuffer) {
      if (!Number.isSafeInteger(bufferId) || bufferId <= 0) { this.stop(); throw new Error('Could not pin the cue buffer.'); }
      this.pinnedBuffer = { sessionId: crypto.randomUUID(), bufferId };
    }
    await this.nvim.request('nvim_buf_set_name', [bufferId, this.fileName]);
    await this.nvim.request('nvim_set_option_value', ['filetype', this.fileType, { buf: bufferId }]);
    await this.nvim.request('nvim_buf_set_lines', [bufferId, 0, -1, true, source.split('\n')]);
    if (this.pinBuffer && !await this.nvim.request('nvim_exec_lua', [observePinnedBuffer, [bufferId]])) {
      this.stop();
      throw new Error('Could not observe the cue buffer.');
    }
    await this.nvim.request('nvim_ui_attach', [this.cols, this.rows, { rgb: true, ext_linegrid: true }]);
    // After attach: Neovim's default insert-mode <C-s> (LSP signature help) would otherwise win.
    if (this.keymap === 'easy') { await this.nvim.request('nvim_exec_lua', [easyKeymap, []]); await this.nvim.request('nvim_command', ['startinsert']); }
    const nvim = this.nvim;
    nvim.listen('tolglow_changed', ([changedBuffer]) => {
      if (this.pinnedBuffer && changedBuffer !== this.pinnedBuffer.bufferId) return;
      const sequence = ++this.changeSequence;
      clearTimeout(this.changeTimer);
      this.changeTimer = setTimeout(async () => {
        try {
          const args = this.pinnedBuffer ? await this.draft().then(draft => [draft.source, draft]) : [await this.text()];
          if (nvim === this.nvim && sequence === this.changeSequence) this.onChange(...args);
        } catch (error) {
          if (nvim === this.nvim && sequence === this.changeSequence) this.onError(error.message);
        }
      }, 200);
    });
    nvim.listen('tolglow_save', () => { if (nvim === this.nvim) this.onSave(); });
    nvim.listen('tolglow_copy', ([text]) => {
      // Within the key press's user activation; Safari may still refuse.
      if (nvim === this.nvim && typeof text === 'string') navigator.clipboard?.writeText(text).catch(() => this.onStatus('The browser refused clipboard access; select and copy again.'));
    });
    nvim.listen('tolglow_closed', ([closedBuffer]) => {
      if (closedBuffer !== this.pinnedBuffer?.bufferId) return;
      // Nothing read before the buffer closed describes what a reopened buffer holds.
      ++this.changeSequence; clearTimeout(this.changeTimer);
      this.onError('The cue buffer was closed in Neovim. Reopen it there or switch editors to continue.');
    });
    if (this.stopped) return;
    this.ready = true; this.resize(); this.input.focus();
    this.onStatus(this.keymap === 'easy'
      ? 'Neovim (Easy keys): type to edit; Ctrl/Cmd-S saves, Z undoes, C/X/V copy, cut and paste, A selects all. Esc reaches normal mode; i returns to typing.'
      : 'Neovim is running in WebAssembly with Bruvbox. Esc returns to normal mode; i inserts. Publish reads the actual buffer. :w writes only the temporary browser filesystem.');
  }
  async text() {
    if (!this.ready) throw new Error('Wait for Neovim to finish loading.');
    if (this.pinnedBuffer) return (await this.readPinned(this.nvim)).lines.join('\n');
    return (await this.nvim.request('nvim_buf_get_lines', [0, 0, -1, true])).join('\n');
  }
  async readPinned(nvim) {
    const snapshot = await nvim.request('nvim_exec_lua', [readPinnedBuffer, [this.pinnedBuffer.bufferId]]);
    if (!snapshot) throw new Error(closedMessage);
    return snapshot;
  }
  // Pinned drafts carry a single native snapshot and the exact UTF-8 digest.
  // The caller also fences replies against its current cue and definition version.
  async draft() {
    if (!this.ready || !this.pinnedBuffer) throw new Error('Open a pinned cue buffer first.');
    const nvim = this.nvim, pinned = this.pinnedBuffer;
    const { lines, changedtick } = await this.readPinned(nvim);
    const source = lines.join('\n');
    const bytes = await crypto.subtle.digest('SHA-256', new TextEncoder().encode(source));
    if (nvim !== this.nvim) throw new Error(closedMessage);
    const sourceSha256 = Array.from(new Uint8Array(bytes), byte => byte.toString(16).padStart(2, '0')).join('');
    return { ...pinned, changedtick, sourceSha256, source };
  }
  // Findings use Neovim's zero-based line and UTF-8 byte columns. Passing []
  // clears this draft's findings without disturbing other diagnostic namespaces.
  // A reply for an earlier draft, a closed buffer, a stopped editor or an exited Neovim
  // resolves false.
  async setDraftDiagnostics(identity, findings) {
    const nvim = this.nvim, pinned = this.pinnedBuffer;
    if (!this.ready || !pinned || identity?.sessionId !== pinned.sessionId || identity.bufferId !== pinned.bufferId) return false;
    try {
      const draft = await this.draft();
      if (identity.changedtick !== draft.changedtick || identity.sourceSha256 !== draft.sourceSha256) return false;
      return await nvim.request('nvim_exec_lua', [applyDraftDiagnostics, [pinned.bufferId, draft.changedtick, findings]]);
    } catch (error) {
      if (nvim !== this.nvim || error.message === closedMessage || error.message === sessionClosedMessage) return false;
      throw error;
    }
  }
  async selection() {
    if (!this.ready) throw new Error('Wait for Neovim to finish loading.');
    const snapshot = await this.nvim.request('nvim_exec_lua', ["local buf=...; if buf~=0 and vim.api.nvim_get_current_buf()~=buf then return false end; return {lines=vim.api.nvim_buf_get_lines(buf,0,-1,true),cursor=vim.api.nvim_win_get_cursor(0),mode=vim.api.nvim_get_mode().mode,anchor=vim.fn.getpos('v')}", [this.pinnedBuffer?.bufferId ?? 0]]);
    if (!snapshot) throw new Error('Focus the cue buffer before reading a selection.');
    const { lines, cursor, mode } = snapshot;
    const byteOffset = (line, byte) => { let chars = 0, bytes = 0; for (const character of line) { const length = new TextEncoder().encode(character).length; if (bytes + length > byte) break; bytes += length; chars += character.length; } return chars; };
    const offset = (row, column) => lines.slice(0, row - 1).reduce((n, line) => n + line.length + 1, 0) + byteOffset(lines[row - 1] || '', column);
    const caret = offset(cursor[0], cursor[1]);
    if (!['v', 'V'].includes(mode)) return { source: lines.join('\n'), cursor: caret, selected: '' };
    const anchor = snapshot.anchor;
    let start = offset(anchor[1], anchor[2] - 1), end = caret;
    if (start > end) [start, end] = [end, start];
    const source = lines.join('\n');
    if (mode === 'V') { start = source.lastIndexOf('\n', start - 1) + 1; const newline = source.indexOf('\n', end); end = newline < 0 ? source.length : newline; }
    else end += String.fromCodePoint(source.codePointAt(end) || 0).length;
    return { source, cursor: caret, selected: source.slice(start, end), start, end };
  }
  async setText(text, cursor) {
    if (!this.ready) return;
    if (this.pinnedBuffer) {
      const prefix = Number.isInteger(cursor) ? text.slice(0, Math.max(0, cursor)).split('\n') : [''];
      const position = [prefix.length, new TextEncoder().encode(prefix.at(-1)).length];
      const written = await this.nvim.request('nvim_exec_lua', [
        "local buf, lines, pos=...; local api=vim.api; if not api.nvim_buf_is_loaded(buf) then return false end; api.nvim_buf_set_lines(buf,0,-1,true,lines); if api.nvim_get_current_buf()==buf then api.nvim_win_set_cursor(0,pos) end; return true",
        [this.pinnedBuffer.bufferId, text.split('\n'), position],
      ]);
      if (!written) throw new Error(closedMessage);
      return;
    }
    await this.nvim.request('nvim_buf_set_lines', [0, 0, -1, true, text.split('\n')]);
    if (Number.isInteger(cursor)) { const prefix = text.slice(0, Math.max(0, cursor)).split('\n'); await this.nvim.request('nvim_win_set_cursor', [0, [prefix.length, new TextEncoder().encode(prefix.at(-1)).length]]); }
    else await this.nvim.request('nvim_command', ['normal! gg']);
  }
  stop() { this.stopped = true; this.ready = false; clearTimeout(this.changeTimer); this.resizeObserver?.disconnect(); this.nvim?.stop(); this.nvim = null; }
  createScreen() {
    const host = this.host; host.replaceChildren(); host.hidden = false;
    this.canvas = document.createElement('canvas'); this.canvas.className = 'nvim-screen'; this.canvas.setAttribute('aria-label', 'Neovim code editor. Choose accessible text editor above for screen readers.');
    this.input = document.createElement('textarea'); this.input.className = 'nvim-input'; this.input.setAttribute('aria-label', 'Neovim keyboard input'); this.input.setAttribute('autocapitalize', 'off'); this.input.setAttribute('autocomplete', 'off'); this.input.spellcheck = false;
    host.append(this.canvas, this.input); this.cols = 80; this.rows = 24; this.cells = []; this.highlights = {}; this.cursor = [0, 0]; this.foreground = 0xf0e3ba; this.background = 0x262525; this.currentMode = 'normal';
    const cell = event => { const rect = this.canvas.getBoundingClientRect(); return [Math.max(0, Math.min(this.rows - 1, Math.floor((event.clientY - rect.top) / this.cellHeight))), Math.max(0, Math.min(this.cols - 1, Math.floor((event.clientX - rect.left) / this.cellWidth)))]; };
    const mouse = (action, event) => { const [row, col] = cell(event); return this.nvim.request('nvim_input_mouse', ['left', action, event.shiftKey ? 'S' : '', 0, row, col]); };
    // Press, drag and release, so a mouse drag selects like any editor.
    this.canvas.addEventListener('pointerdown', event => {
      this.input.focus(); if (!this.ready || event.button !== 0) return; event.preventDefault();
      this.canvas.setPointerCapture?.(event.pointerId); this.dragging = cell(event).join();
      mouse('press', event).catch(error => this.onError(error.message));
    });
    this.canvas.addEventListener('pointermove', event => {
      if (!this.ready || !this.dragging) return; if (!(event.buttons & 1)) { this.dragging = null; return; } const at = cell(event).join(); if (at === this.dragging) return;
      this.dragging = at; mouse('drag', event).catch(() => {});
    });
    const release = event => { if (!this.dragging) return; this.dragging = null; if (this.ready) mouse('release', event).catch(() => {}); };
    this.canvas.addEventListener('pointerup', release); this.canvas.addEventListener('pointercancel', release); this.canvas.addEventListener('lostpointercapture', release);
    this.input.addEventListener('keydown', event => {
      if (event.isComposing) return;
      const lower = event.key.toLowerCase();
      if (this.keymap === 'easy') {
        // Cmd on a Mac is Ctrl in Neovim; the browser keeps paste (Ctrl/Cmd-V) so it arrives as a paste event.
        if ((event.metaKey || event.ctrlKey) && lower === 'v') return;
        // Neovim reads <C-Z> as <C-z>, so Ctrl-Shift-Z (redo) keeps its Shift explicitly.
        if ((event.metaKey || (event.ctrlKey && event.shiftKey)) && lower.length === 1 && 'szayxc'.includes(lower)) { event.preventDefault(); this.send(`<C-${event.shiftKey ? 'S-' : ''}${lower}>`); return; }
      }
      if (event.metaKey || (event.ctrlKey && event.shiftKey && lower === 'v')) return;
      const named = namedKeys[event.key], prefix = `${event.ctrlKey ? 'C-' : ''}${event.altKey ? 'A-' : ''}${named && event.shiftKey ? 'S-' : ''}`;
      const key = named ? `<${prefix}${named}>` : event.key.length === 1 ? prefix ? `<${prefix}${event.key}>` : event.key === '<' ? '<lt>' : event.key : null;
      if (key) { event.preventDefault(); this.send(key); }
    });
    this.input.addEventListener('input', event => { if (event.isComposing) return; if (this.input.value) this.paste(this.input.value); this.input.value = ''; });
    this.input.addEventListener('paste', event => { event.preventDefault(); this.paste(event.clipboardData.getData('text/plain')); });
    this.resizeObserver = new ResizeObserver(() => this.resize()); this.resizeObserver.observe(this.canvas); this.resize();
  }
  async send(keys) { if (this.ready) try { await this.nvim.request('nvim_input', [keys]); } catch (error) { this.onError(error.message); } }
  async paste(text) {
    if (!this.ready) return;
    try { if (text.length > 8000) throw new Error('Paste at most 8,000 characters at a time in Neovim; use the accessible editor for larger definitions.'); await this.nvim.request('nvim_paste', [text, false, -1]); } catch (error) { this.onError(error.message); }
  }
  resize() {
    if (!this.canvas) return;
    const bounds = this.canvas.getBoundingClientRect(); if (!bounds.width) return;
    const ratio = window.devicePixelRatio || 1; this.canvas.width = Math.round(bounds.width * ratio); this.canvas.height = Math.round(bounds.height * ratio); this.ratio = ratio;
    const context = this.canvas.getContext('2d'); context.font = '12px monospace'; this.cellWidth = context.measureText('M').width; this.cellHeight = 17;
    this.cols = Math.max(20, Math.min(240, Math.floor(bounds.width / this.cellWidth))); this.rows = Math.max(8, Math.min(80, Math.floor(bounds.height / this.cellHeight)));
    if (this.ready) this.nvim.request('nvim_ui_try_resize', [this.cols, this.rows]).catch(error => this.onError(error.message));
    this.draw();
  }
  redraw(events) {
    for (const [name, ...entries] of events) for (const entry of entries) {
      const [grid, a, b, c, d, e] = entry;
      switch (name) {
        case 'grid_resize': if (grid === 1) { this.cols = a; this.rows = b; this.cells = Array.from({ length: b }, () => Array.from({ length: a }, () => [' ', 0])); } break;
        case 'grid_clear': if (grid === 1) this.cells.forEach(row => row.fill([' ', 0])); break;
        case 'grid_line': if (grid === 1 && this.cells[a]) { let column = b, highlight = 0; for (const [text, attr, count = 1] of c) { if (attr !== undefined) highlight = attr; for (let n = 0; n < count; n++) { if (column < this.cols) this.cells[a][column] = [text, highlight]; column++; } } } break;
        case 'grid_scroll': if (grid === 1) { const old = this.cells.map(row => row.slice()); for (let row = a; row < b; row++) for (let col = c; col < d; col++) this.cells[row][col] = row + e >= a && row + e < b ? old[row + e][col] : [' ', 0]; } break;
        case 'grid_cursor_goto': if (grid === 1) this.cursor = [a, b]; break;
        case 'hl_attr_define': this.highlights[grid] = a; break;
        case 'default_colors_set': if (grid >= 0) this.foreground = grid; if (a >= 0) this.background = a; break;
        case 'mode_change': this.currentMode = grid; break;
      }
    }
    if (!this.drawPending) { this.drawPending = true; requestAnimationFrame(() => { this.drawPending = false; this.draw(); }); }
  }
  draw() {
    if (!this.canvas || !this.cellWidth) return;
    const ctx = this.canvas.getContext('2d'); ctx.setTransform(this.ratio, 0, 0, this.ratio, 0, 0); ctx.fillStyle = color(this.background); ctx.fillRect(0, 0, this.canvas.width / this.ratio, this.canvas.height / this.ratio); ctx.textBaseline = 'top';
    for (let row = 0; row < this.cells.length; row++) for (let col = 0; col < this.cells[row].length; col++) {
      const [text, attr] = this.cells[row][col], hl = this.highlights[attr] || {}; let fg = hl.foreground ?? this.foreground, bg = hl.background ?? this.background;
      if (hl.reverse) [fg, bg] = [bg, fg];
      const cursor = row === this.cursor[0] && col === this.cursor[1]; if (cursor && !this.currentMode.startsWith('insert')) [fg, bg] = [bg, fg];
      ctx.fillStyle = color(bg); ctx.fillRect(col * this.cellWidth, row * this.cellHeight, this.cellWidth + .3, this.cellHeight);
      ctx.fillStyle = color(fg); ctx.font = `${hl.italic ? 'italic ' : ''}${hl.bold ? 'bold ' : ''}12px monospace`; ctx.fillText(text, col * this.cellWidth, row * this.cellHeight + 2);
      if (hl.underline || hl.undercurl) { ctx.fillStyle = color(hl.special ?? fg); ctx.fillRect(col * this.cellWidth, row * this.cellHeight + 15, this.cellWidth, 1); }
      if (cursor && this.currentMode.startsWith('insert')) { ctx.fillStyle = color(fg); ctx.fillRect(col * this.cellWidth, row * this.cellHeight, 2, this.cellHeight); }
    }
  }
}
