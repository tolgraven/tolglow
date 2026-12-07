import test from 'node:test';
import assert from 'node:assert/strict';
import {convert, convertValue, num, remainingPx} from '../../../dev/studio/px-to-rem.mjs';

test('rounds away from zero so Chrome layout units truncate back to the px', () => {
  assert.equal(num(4 / 14), '.2858');
  assert.equal(num(-4 / 14), '-.2858');
});

test('a zero keeps its unit wherever calc() could see it', () => {
  assert.equal(convert('.a{--g:0px;width:calc(100% - 0px);margin:0px}'),
               '.a{--g:0rem;width:calc(100% - 0rem);margin:0}');
});

test('tokens only on exact matches; line widths only on borders', () => {
  assert.equal(convertValue('padding', '7px 14px'), 'var(--space-xs) var(--space-m)');
  assert.equal(convertValue('padding', '8px'), '.5715rem');
  assert.equal(convertValue('margin', '-14px'), 'calc(-1 * var(--space-m))');
  assert.equal(convertValue('border', '1px solid'), 'var(--line-width-hair) solid');
  assert.equal(convertValue('box-shadow', '0 1px 2px #000'), '0 .0715rem .1429rem #000');
});

test('strings, url() and comments are left alone; preludes use their own divisor', () => {
  assert.equal(convert('.a{content:"10px";background:url(x7px.png) 7px 0}'),
               '.a{content:"10px";background:url(x7px.png) .5rem 0}');
  assert.equal(convert('.a{padding:7px; /* n */ margin:14px}'), '.a{padding:var(--space-xs); /* n */ margin:var(--space-m)}');
  assert.equal(convert('/* c */ @media (max-width:600px){.a{top:14px}}'), '/* c */ @media (max-width:37.5rem){.a{top:var(--space-m)}}');
  assert.equal(convert('@container (max-width:360px){.a{top:1rem}}'), '@container (max-width:25.7143rem){.a{top:1rem}}');
});

test('--check ignores px in strings and url()', () => {
  assert.equal(remainingPx('.a{content:"3px";background:url(a2px.png);top:2PX}'), 1);
});

test('--preludes converts breakpoints only', () => {
  assert.equal(convert('@media (max-width:600px){.a{top:14px}}', {preludesOnly: true}),
               '@media (max-width:37.5rem){.a{top:14px}}');
});

test('the root font size becomes a percentage of the browser size, not rem', () => {
  assert.equal(convert(':root{--r:16px;font:14px/1.5 Inter}.a{font:14px/1.5 Inter}'),
               ':root{--r:1.1429rem;font:87.5%/1.5 Inter}.a{font:1rem/1.5 Inter}');
});

test('root detection survives comments and lists; only the font size becomes %', () => {
  assert.equal(convert(':root /*c*/ {font-size:14px}'), ':root /*c*/ {font-size:87.5%}');
  assert.equal(convert(':root, html{font:14px/20px X}'), ':root, html{font:87.5%/20px X}');
  assert.equal(convert('html{font:italic 14px X}'), 'html{font:italic 87.5% X}');
});

test('a property a script-read property takes through var() stays px', () => {
  assert.equal(convert('.a{--slot-detail-col:172px;--slot-col:var(--slot-detail-col,172px);--other:14px}'),
               '.a{--slot-detail-col:172px;--slot-col:var(--slot-detail-col,172px);--other:1rem}');
});
