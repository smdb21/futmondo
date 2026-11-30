const assert=require('node:assert/strict');
const {chromium}=require('playwright-core');

(async()=>{
  const browser=await chromium.launch({executablePath:process.env.CHROMIUM_PATH,args:['--no-sandbox','--disable-dev-shm-usage']});
  try {
    const page=await browser.newPage({viewport:{width:320,height:740}});
    page.setDefaultTimeout(8000);
    const errors=[];
    page.on('pageerror',e=>errors.push(e.message));
    await page.goto('http://127.0.0.1:'+(process.env.STAT_FIXTURE_PORT||'17977'));
    const button=name=>page.getByRole('button',{name,exact:true});
    const summary=page.locator('#game-summary');
    await summary.getByText('0 of 4 saved').waitFor();
    assert.deepEqual((await summary.locator('dt').allTextContents()).slice(0,3).map(label=>label.trim()),['Status','Next round','Time until round 1 kicks off']);
    assert.ok(await summary.evaluate(el=>el.getBoundingClientRect().bottom<=document.querySelector('nav.fm-home-grid').getBoundingClientRect().top));
    const menuReads=await page.locator('#reads').innerText();
    await button('Instructions').press('Enter');
    await page.getByRole('heading',{name:'Instructions',exact:true}).waitFor();
    await button('Game menu').press('Enter');
    await button('Instructions').waitFor();
    assert.equal(await page.locator('#reads').innerText(),menuReads);
    for(const width of [320,1280]) {
      await page.setViewportSize({width,height:780});
      assert.ok(await page.evaluate(()=>document.documentElement.scrollWidth<=innerWidth));
    }
    await page.locator('button[data-section="config"]').click();
    const count=page.getByLabel('Players per manager');
    assert.equal(await count.inputValue(),'4');
    await count.fill('6');
    await page.getByLabel('Enable Stats Round').uncheck();
    await button('Save game settings').click();
    await summary.getByText('Game inactive').waitFor();
    assert.equal(await count.inputValue(),'6');
    const colors=[];
    for(const theme of ['dark','light']) {
      await page.evaluate(t=>document.documentElement.setAttribute('data-fm-theme',t),theme);
      colors.push(await page.locator('[data-fm-game]').first().evaluate(el=>getComputedStyle(el).getPropertyValue('--fm-game-color').trim()));
    }
    assert.deepEqual(colors,['#ffd384','#754700']);
    await button('Make picks').focus();
    await page.keyboard.press('Enter');
    const picker=page.locator('#game-players');
    await picker.waitFor({state:'attached'});
    const reads=await page.locator('#reads').innerText();
    await page.getByRole('button',{name:'Barcelona',exact:true}).click();
    assert.deepEqual(await picker.evaluate(el=>el.selectize.search('').items.map(i=>i.id)),['b','d']);
    await picker.evaluate(el=>el.selectize.setValue(['b']));
    assert.equal(await page.locator('#reads').innerText(),reads);
    await button('Save and lock (1)').click();
    await summary.getByText('1 of 4 saved').waitFor();
    await button('Other managers’ picks').click();
    await page.getByText(/Save all your picks to see/).waitFor();
    await button('Make picks').click();
    await picker.waitFor({state:'attached'});
    assert.ok(await picker.evaluate(el=>!el.selectize.options.b));
    await picker.evaluate(el=>el.selectize.setValue(['a','c','d']));
    await button('Save and lock (3)').click();
    await summary.getByText('4 of 4 saved').waitFor();
    await summary.getByText('Other managers’ picks unlocked').waitFor();
    await page.locator('button[data-section="results"]').click();
    await page.getByText('Rival · 1 of 4 saved').waitFor();
    await page.getByText('Ana',{exact:true}).waitFor();
    await page.evaluate(()=>window.fmLanguage.switchTo('es-ES'));
    await summary.getByText('4 de 4 guardados').waitFor();
    await page.getByText('Rival · 1 de 4 guardados').waitFor();
    await button('Configuración').click();
    assert.equal(await page.getByLabel('Jugadores por participante').inputValue(),'6');
    await page.setViewportSize({width:320,height:780});
    assert.ok(await page.evaluate(()=>document.documentElement.scrollWidth<=innerWidth));
    const back = button('Menú del juego');
    await back.waitFor();
    assert.equal(await summary.isVisible(),false);
    assert.equal(await button('Configuración').isVisible(),false);
    await back.press('Enter');
    await button('Configuración').waitFor();
    assert.equal(await page.getByLabel('Jugadores por participante').isVisible(),false);
    await summary.getByText('4 de 4 guardados').waitFor();
    await page.goto('http://127.0.0.1:'+(process.env.STAT_FIXTURE_PORT||'17977')+'/?cards');
    await page.locator('button[data-section="entry"]').click();
    await page.getByText(/Roja directa \+3 · Penalti cometido \+3 · Amarilla \+1 · Penalti fallado \+2/).waitFor();
    await page.evaluate(()=>window.fmLanguage.switchTo('en'));
    await page.getByText(/Own goal \+4 · Straight red \+3 · Penalty conceded \+3 · Yellow \+1 · Missed penalty \+2/).waitFor();
    assert.deepEqual(errors,[]);
    console.log('PASS saved admin settings, bilingual configuration and partial reveal, locked map selections, keyboard, mobile/desktop, theme accents, zero filter reads');
  } finally {await browser.close();}
})().catch(e=>{console.error(e.message);process.exitCode=1;});
