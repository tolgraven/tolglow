// Run via lein run -m tolglow.qa.workspace-layout with a built Studio bundle.
import assert from 'node:assert/strict';
import {mkdir,writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {chromium} from 'playwright-core';

const [origin,out]=process.argv.slice(2);
await mkdir(out,{recursive:true});
const browser=await chromium.launch({executablePath:process.env.CHROMIUM_PATH || '/usr/bin/chromium'});
const measurements={};

async function measure(page) {
  return page.evaluate(()=>{
    const rect=selector=>{
      const {x,y,width,height}=document.querySelector(selector).getBoundingClientRect();
      return [x,y,width,height].map(Math.round);
    };
    return {source:rect('#workspace-source'),save:rect('.workspace-save-bar button'),
      nav:rect('.workspace-panes'),repository:rect('.workspace-repositories button'),
      overflow:document.documentElement.scrollWidth-innerWidth};
  });
}

async function screenshot(page,name) {
  await page.evaluate(()=>window.scrollTo(0,0));
  await page.screenshot({path:join(out,name+'.png')});
}

async function exerciseEditor(page) {
  const pane=name=>page.getByRole('navigation',{name:'Development workspace views'}).getByRole('button',{name,exact:true});
  const engine=page.getByRole('combobox',{name:'Application file editor engine'});
  const source=page.locator('#workspace-source');
  const original=await source.inputValue();
  const modified=original+'\n(def brightness 0.5)\n';
  await source.fill(modified);
  await engine.selectOption('neovim');
  await page.getByText(/Neovim is ready/).first().waitFor({timeout:90000});
  await screenshot(page,'ipad-neovim');
  await pane('Coding agent').click();
  const prompt=page.locator('#application-agent-prompt');
  await prompt.fill('Review the fixture definition.');
  await screenshot(page,'ipad-agent');
  await pane('Files').click();
  await page.getByText(/Neovim is ready/).first().waitFor({timeout:90000});
  await engine.selectOption('text');
  assert.equal((await source.inputValue()).trimEnd(),modified.trimEnd());
  await page.getByRole('button',{name:'Save file',exact:true}).click();
  await page.waitForFunction(()=>!document.querySelector('.workspace-file-heading')?.textContent.includes('Unsaved edits'));
  await pane('Diff').click();
  await page.locator('.workspace-diff-text').filter({hasText:'+\u0028def brightness 0.5)'}).first().waitFor();
  await screenshot(page,'ipad-diff');
  await pane('Coding agent').click();
  assert.equal(await prompt.inputValue(),'Review the fixture definition.');
  await pane('Checks & preview').click();
  await page.getByRole('heading',{name:'Checks and review readiness'}).waitFor();
  await pane('Terminal').click();
  await page.locator('.workspace-terminal-slot').waitFor();
  await pane('Files').click();
  await page.getByRole('group',{name:'Paired repositories'}).getByRole('button',{name:/Afterglow/i}).click();
  await page.locator('.workspace-file[title="src/core.clj"]').click();
  assert.equal(await source.inputValue(),original);
}

// Launch settings lock while a session runs, and the pane opens one on first show.
async function endShell(page) {
  await page.getByRole('button',{name:'End shell',exact:true}).click();
  await page.getByRole('button',{name:'Open shell',exact:true}).waitFor();
}

// The terminal pane is the terminal: it spans the pane and reaches the viewport bottom.
async function terminalPane(page,height) {
  const pane=name=>page.getByRole('navigation',{name:'Development workspace views'}).getByRole('button',{name,exact:true});
  await pane('Terminal').click();
  const screen=page.locator('.studio-terminal__screen');
  await screen.waitFor();
  const [slot,box]=await Promise.all([page.locator('.workspace-terminal-slot').boundingBox(),screen.boundingBox()]);
  assert.equal(Math.round(box.width),Math.round(slot.width),'terminal spans the pane');
  assert.ok(box.y+box.height<=height+1 && box.y+box.height>height-80,'terminal fills to the viewport bottom '+JSON.stringify(box));
  // The pane opens a login shell on its first mount.
  await page.getByRole('button',{name:'End shell',exact:true}).waitFor();
  await screenshot(page,'desktop-terminal');
  await endShell(page);
  await page.getByRole('button',{name:'Terminal launch options'}).click();
  const options=page.locator('.studio-terminal__popover');
  // A wrapping label's text includes the option names, so find the select directly.
  await options.locator('select:has(option[value="tmux"])').selectOption('tmux');
  await options.getByRole('textbox').first().waitFor();
  await screenshot(page,'desktop-terminal-options');
  await options.locator('select:has(option[value="tmux"])').selectOption('shell');
  await page.getByRole('button',{name:'Terminal launch options'}).click();
  await pane('Files').click();
}

// Field titles sit inside the control's top-right corner and never overlap
// the value: the control reserves room for the title on its right.
async function fieldTitles(page) {
  const pane=name=>page.getByRole('navigation',{name:'Development workspace views'}).getByRole('button',{name,exact:true});
  await page.goto(origin+'/develop');
  await page.waitForFunction(()=>document.querySelector('.workspace-selection select')?.value==='studio-layout');
  await pane('Terminal').click();
  await endShell(page);
  await page.getByRole('button',{name:'Terminal launch options'}).click();
  const options=page.locator('.studio-terminal__popover');
  await options.locator('select:has(option[value="tmux"])').selectOption('tmux');
  const fields=await options.evaluate(root=>[...root.querySelectorAll('.field')].map(field=>{
    const title=field.querySelector('.field__title').getBoundingClientRect();
    const control=field.querySelector('input,select').getBoundingClientRect();
    const pad=parseFloat(getComputedStyle(field.querySelector('input,select')).paddingRight);
    return {title:field.querySelector('.field__title').textContent,
            inside:title.left>=control.left&&title.right<=control.right&&title.top>=control.top&&title.bottom<=control.bottom,
            clear:control.right-pad<=title.left+1};
  }));
  assert.ok(fields.length>=4,'terminal options show their fields');
  for (const f of fields) {
    assert.ok(f.inside,`${f.title} title sits inside its control`);
    assert.ok(f.clear,`${f.title} value stops before its title`);
  }
  await options.screenshot({path:join(out,'field-terminal.png')});
  await options.locator('select:has(option[value="tmux"])').selectOption('shell');
  await page.keyboard.press('Escape');
  await pane('Files').click();
}

// Hold the provider response in the browser to exercise the pane lifetime without starting an external agent.
async function delayedStart(page) {
  let observed,release;
  const sent=new Promise(resolve=>{observed=resolve;});
  const allowed=new Promise(resolve=>{release=resolve;});
  let starts=0,accepted=false;
  const task={id:'local-ack-fixture',name:'Held command',status:'completed'};
  await page.route('**/api/application-agents**',async route=>{
    const op=new URL(route.request().url()).pathname.split('/').pop();
    let body;
    if (op==='start') {
      starts++;observed();await allowed;accepted=true;body=task;
    } else if (op==='events') {
      body={'task-id':task.id,status:'completed',cursor:0,events:[]};
    } else if (op==='status') {
      body=task;
    } else {
      body={'runner-ready?':true,providers:[{id:'codex','configured?':true}],tasks:accepted?[task]:[]};
    }
    await route.fulfill({json:body});
  });
  const pane=name=>page.getByRole('navigation',{name:'Development workspace views'}).getByRole('button',{name,exact:true});
  const start=page.locator('#application-agent-start');
  const prompt=page.locator('#application-agent-prompt');
  await pane('Coding agent').click();
  await prompt.fill('First request');
  await start.click();
  await sent;
  await pane('Files').click();
  await pane('Coding agent').click();
  assert.equal(await start.isDisabled(),true);
  await prompt.fill('Keep this new draft');
  await pane('Files').click();
  const receipt=page.waitForResponse(r=>r.url().endsWith('/api/application-agents/start'));
  release();
  await receipt;
  await pane('Coding agent').click();
  await page.locator('.application-agent-task[aria-pressed="true"]').filter({hasText:'Held command'}).waitFor();
  assert.equal(await prompt.inputValue(),'Keep this new draft');
  assert.equal(starts,1);
}

async function verifySize(name,width,height) {
  const page=await browser.newPage({viewport:{width,height},hasTouch:name!=='desktop'});
  // Layout checks measure the plain-text editor; exerciseEditor switches to Neovim itself.
  await page.addInitScript(()=>localStorage.setItem('tolglow.editor.engine','text'));
  const errors=[];
  page.on('pageerror',error=>errors.push(error.message));
  try {
    await page.goto(origin+'/develop');
    const create=page.getByRole('button',{name:'Create workspace',exact:true});
    if (name==='phone') {
      await create.waitFor();
      await screenshot(page,'phone-create');
      await page.getByLabel(/Workspace ID/).fill('studio-layout');
      await create.click();
    }
    await page.waitForFunction(()=>document.querySelector('.workspace-selection select')?.value==='studio-layout');
    assert.equal(await create.isVisible(),false);
    await page.locator('.workspace-file[title="src/core.clj"]').click();
    await page.locator('#workspace-source').waitFor();
    // The textarea's own text is transparent; the coloured copy must hold the source.
    await page.waitForFunction(()=>document.querySelector('.code-area__highlight code')?.innerHTML.includes('hljs-'),null,{timeout:5000});
    await screenshot(page,name);
    const m=measurements[name]=await measure(page);
    assert.equal(m.overflow,0);
    assert.ok(m.source[1]<height*.65,name+' source starts in first viewport');
    assert.ok(m.save[1]+m.save[3]<height,name+' save is accessible with the buffer');
    // Touch devices keep 44 px targets; a mouse-only desktop uses --control-h (2.75rem, 38.5 px).
    const target=name==='desktop'?38:44;
    assert.ok(m.repository[3]>=target && m.save[3]>=target,name+' control heights '+JSON.stringify(m));
    if (name==='phone') {
      const browse=page.getByRole('button',{name:'Browse files'});
      await browse.tap();
      await page.locator('.workspace-file[title="src/core.clj"]').waitFor();
      await page.getByRole('button',{name:'Hide file browser'}).tap();
      await page.getByRole('button',{name:'New workspace'}).tap();
      await create.waitFor();
      await page.getByRole('button',{name:'New workspace'}).tap();
    }
    if (name==='ipad') await exerciseEditor(page);
    if (name==='desktop') await terminalPane(page,height);
    if (name==='desktop') await delayedStart(page);
    if (name==='desktop') await fieldTitles(page);
    assert.deepEqual(errors,[]);
  } finally {await page.close();}
}

try {
  for (const d of [['phone',390,844],['ipad',1024,768],['desktop',1440,900]]) await verifySize(...d);
  await writeFile(join(out,'metrics.json'),JSON.stringify(measurements,null,2)+'\n');
  console.log(JSON.stringify(measurements));
} finally {await browser.close();}
