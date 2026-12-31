// PW=/path/to/playwright-core CHROME=/path/to/chromium node _tests/all-browser.mjs [URL]
// No remote documents needed: verify the iframe requests rather than running 100 apps.
import { createRequire } from 'node:module';
import assert from 'node:assert/strict';
const {chromium} = createRequire(import.meta.url)(process.env.PW || 'playwright');
const url = process.argv[2] || 'http://127.0.0.1:4000/all/';
const browser = await chromium.launch({executablePath:process.env.CHROME});
const errors = [], media = [], hits = [];
const cases = {
  Harbour:'android-utils/about/harbour/', Chirp:'tools/about/chirp/', Culture:'paratenic/culture.html',
  Cursive:'tools/about/cursive/', Outbox:'tools/about/outbox/', Tyler:'apple-utils/about/tyler/',
  Flotilla:'android-utils/about/flotilla/', Omni:'omni-cli/', 'Omni Android':'android-utils/about/omni/',
  'Omni Apple':'apple-utils/about/omni/', 'Orbit Drums':'android-utils/about/orbit-drums/',
  Chladni:'playground/chladni/', 'Playground overview':'playground/overview/',
};
async function open(width, hash='', options={}) {
  const p = await browser.newPage({viewport:{width,height:844},...options});
  p.setDefaultTimeout(4500);
  p.on('pageerror', e=>errors.push(e.message));
  await p.route('**/*', async r=>{
    const req = r.request(), type = req.resourceType();
    if (type === 'media' || /\.(mp4|webm|m3u8)(\?|$)/.test(req.url())) {
      media.push(req.url());
      return r.abort();
    }
    if (type === 'document' && req.frame() !== p.mainFrame()) {
      hits.push(req.url());
      return r.fulfill({contentType:'text/html',body:'<title>Fixture</title>'});
    }
    if (!req.url().startsWith(url)) return r.abort();
    return r.continue();
  });
  await p.goto(url+hash, {timeout:30000});
  assert.match(await p.getAttribute('meta[name=robots]','content'),/noindex/);
  return p;
}
async function selected(p, path) {
  const dest = 'https://a.skh.am/' + path;
  await p.waitForFunction(u => document.querySelector('#view').dataset.url === u, dest);
  await p.frames()[1].waitForURL(dest);
  assert.equal(await p.getAttribute('#open','href'),dest);
  assert.equal(hits.at(-1),dest);
}
async function fits(p) {
  const spills = await p.evaluate(()=>[...document.querySelectorAll('html,body,.shell,.viewer,.bar,.atlas,.cover,.page,.chapters,.index,.categories,.lists,.group,li,.screenings')]
    .filter(e=>e.clientWidth && e.scrollWidth > e.clientWidth+1).map(e=>[e.className,e.scrollWidth-e.clientWidth]));
  assert.deepEqual(spills,[],p.url()+' '+p.viewportSize().width+' '+JSON.stringify(spills));
}
try {
  const p = await open(1400);
  const names = await p.locator('#sites li').evaluateAll(rows=>rows.map(r=>r.dataset.name));
  assert(names.length>=40);
  for (const personal of ['alex','eddie','xmas']) assert(!names.includes(personal),personal);
  for (const [query,path] of Object.entries(cases)) {
    await p.fill('#q',query);
    const first = p.locator('#results .go').first();
    assert.equal(await first.getAttribute('href'),'https://a.skh.am/'+path,query);
    if (query==='Omni') {
      const top = await p.locator('#results .go').evaluateAll(rows=>rows.slice(0,3).map(a=>a.href));
      for (const slug of ['omni-cli/','apple-utils/about/omni/','android-utils/about/omni/']) assert(top.some(u=>u.endsWith(slug)));
    }
    await p.press('#q','Enter');
    await selected(p,path);
    await p.click('#back');
    await p.waitForSelector('#view',{state:'hidden'});
    assert.equal(await p.inputValue('#q'),query);
  }
  for (const name of names) {
    await p.fill('#q',name);
    assert.equal(await p.locator('#results li').first().getAttribute('data-name'),name);
  }
  console.log('Search + Enter + Back:',Object.keys(cases).length,'; exact slugs:',names.length);
  await p.press('#q','Escape');
  await p.press('#q','Escape');
  await p.keyboard.press('[');
  assert.equal(await p.isVisible('#q'),false);
  assert(await p.locator('.viewer').evaluate(e=>e.clientWidth===innerWidth));
  await p.keyboard.press('/');
  await p.waitForSelector('#q:focus');
  await p.keyboard.type('Omni');
  await p.keyboard.press('ArrowDown');
  await p.keyboard.press('ArrowDown');
  assert.equal(await p.evaluate(()=>document.activeElement.parentElement.dataset.name),'android-utils/omni');
  await p.keyboard.press('ArrowUp');
  await p.keyboard.press('Enter');
  await selected(p,'omni-cli/');
  await p.goBack();
  await p.waitForSelector('#view',{state:'hidden'});
  await p.press('#split','ArrowRight');
  assert.equal((await p.locator('#index').boundingBox()).width,328);
  await p.click('[data-list=apps]');
  await p.click('#more');
  assert.equal(await p.locator('#apps li').count(),100);
  await p.click('[data-list=sites]');
  for (const width of [360,390,460,720,721,1024,1280,1440]) {
    await p.setViewportSize({width,height:800});
    for (const id of ['agents','workspace','music','systems']) {
      await p.click(`[data-chapter=${id}]`);
      await p.waitForSelector(`.journey[data-route=${id}]:visible`);
      assert.equal(await p.locator('.journey:visible .stops li').count(),5);
      await fits(p);
    }
  }
  await p.click('#theme');
  await p.click('.journey:visible .start');
  await selected(p,'nix-reflect/');
  await p.click('#next');
  await selected(p,'collective-public/');
  await p.click('#back');
  await selected(p,'nix-reflect/');
  await p.click('#return');
  await p.waitForSelector('#view',{state:'hidden'});
  await p.click('#cinema');
  await p.waitForFunction(()=>document.querySelector('.atlas').scrollTop>0);
  assert.deepEqual(media,[]);
  await p.locator('.film').first().click();
  await p.waitForSelector('dialog[open]');
  assert.equal(await p.getAttribute('video','src'),await p.locator('.film').first().getAttribute('href'));
  await p.keyboard.press('Escape');
  await p.waitForSelector('video[src]',{state:'detached'});
  await p.close();
  console.log('Keyboard, rail, chapter navigation, 8 widths × 4 chapters, no speculative media, player cleanup passed');
  for (const width of [360,390]) {
    const m = await open(width,'',{hasTouch:true,isMobile:true,colorScheme:'dark'});
    await m.tap('#q');
    await m.waitForSelector('#q:focus');
    await m.keyboard.type('Tyler');
    await fits(m);
    await m.locator('#results .go').first().tap();
    await selected(m,cases.Tyler);
    await fits(m);
    await m.tap('#back');
    await m.waitForSelector('#results .go');
    assert.equal(await m.inputValue('#q'),'Tyler');
    await m.tap('#home');
    await m.tap('[data-chapter=music]');
    await m.tap('[data-stop="playground/harp"]');
    await selected(m,'playground/harp/');
    await fits(m);
    await m.goBack();
    await m.waitForSelector('.journey[data-route=music]:visible');
    await m.close();
  }
  const deep = await open(1280,'#/suplex');
  await selected(deep,'suplex/');
  await deep.click('#back');
  await deep.waitForSelector('#view',{state:'hidden'});
  await deep.goto(url+'#/tools/chirp');
  await selected(deep,cases.Chirp);
  await deep.close();
  // The frame painted before app.js arrives already has the theme and the layout.
  for (const [width,hash,scheme,saved,dark] of [
    [390,'','dark',null,true],[1280,'','dark',null,true],[1280,'','light','dark',true],[390,'','dark','light',false],
    [390,'#/suplex','dark',null,true],[1280,'#search','light',null,false],
  ]) {
    const early = await browser.newPage({viewport:{width,height:844},colorScheme:scheme});
    if (saved) await early.addInitScript(t=>localStorage.setItem('all.theme',t),saved);
    let release;
    const held = new Promise(r=>{ release = r; });
    await early.route('**/*',async r=>{
      if (!r.request().url().startsWith(url)) return r.abort();
      if (r.request().url().endsWith('/app.js')) await held;
      return r.continue();
    });
    await early.goto(url+hash,{waitUntil:'commit'});
    await early.waitForSelector('#catalogue',{state:'attached'});
    const look = () => early.evaluate(()=>({
      paper:getComputedStyle(document.body).backgroundColor, classes:[...document.body.classList].filter(c=>c!=='loading').sort().join(' '),
      list:!!document.querySelector('#lists').offsetHeight, journeys:[...document.querySelectorAll('.journey')].filter(e=>e.offsetHeight).length,
    }));
    const first = await look();
    assert.equal(first.paper,dark?'rgb(24, 33, 36)':'rgb(250, 249, 244)');
    release();
    await early.waitForFunction(()=>document.querySelector('[data-chapter][aria-current=true]'));
    assert.deepEqual(first,await look(),`${width} ${hash} ${scheme} ${saved}`);
    await early.close();
  }
  const broken = await browser.newPage({viewport:{width:390,height:844}});
  await broken.route('**/*',r=>!r.request().url().startsWith(url)||r.request().url().endsWith('/app.js')?r.abort():r.continue());
  await broken.goto(url);
  assert(await broken.locator('#sites .go').first().isVisible(),'the plain directory is there when app.js cannot load');
  await broken.close();
  const bare = await open(390,'',{javaScriptEnabled:false});
  assert.equal(await bare.locator('#sites .go:visible').count(),names.length);
  assert(await bare.isVisible('[data-name="tools/chirp"] .go'));
  await bare.close();
  assert.deepEqual(errors,[]);
  console.log('Phone taps, touch keyboard, Back, original and nested hashes, no-JS links, first paint, noindex passed');
} finally {await browser.close();}
