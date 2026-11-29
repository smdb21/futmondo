const assert = require('node:assert/strict');
const {chromium} = require('playwright-core');
(async()=>{
  const browser = await chromium.launch({executablePath:process.env.CHROMIUM_PATH,args:['--no-sandbox','--disable-dev-shm-usage']});
  try {
    const page = await browser.newPage({viewport:{width:320,height:740}});
    await page.goto('http://127.0.0.1:'+(process.env.DUEL_FIXTURE_PORT||'17969'));
    await page.getByText('7.25',{exact:true}).waitFor();
    const reads = () => page.locator('#reads').innerText();
    const base = Number(await reads());
    const grid = page.getByRole('radiogroup');
    const admin = grid.locator('label').filter({has:page.locator('[value="admin"]')});
    const mine = grid.getByRole('radio',{name:'My duel',exact:true});
    assert.ok(await mine.isChecked());
    await mine.focus();
    await page.keyboard.press('ArrowRight');
    await page.waitForFunction(()=>document.querySelector('#game-mode input:checked').value==='league');
    await page.keyboard.press('ArrowLeft');
    await page.waitForFunction(()=>document.querySelector('#game-mode input:checked').value==='mine');
    const toggle = page.locator('#game-toggle');
    await admin.getByText('Admin',{exact:true}).waitFor();
    assert.equal(await toggle.isVisible(),false);
    await admin.click();
    await toggle.getByText('Disable future Squad Duels draws',{exact:true}).waitFor();
    assert.ok(await toggle.evaluate(el=>el.getBoundingClientRect().right<=innerWidth));
    assert.equal(Number(await reads()),base);
    assert.equal(base,1);
    assert.equal(await page.locator('.fm-duel').isVisible(),false);
    await grid.getByText('My duel',{exact:true}).click();
    await page.locator('.fm-duel h3').first().filter({hasText:'Alpha'}).waitFor();
    assert.equal(await page.locator('.fm-duel-row').count(),14);
    assert.equal(await page.locator('.fm-duel h3').first().innerText(),'Alpha');
    for (const width of [320,1280]) {
      await page.setViewportSize({width,height:780});
      const positions = await grid.locator('label').evaluateAll(labels=>labels.map(el=>el.getBoundingClientRect().top));
      assert.equal(positions.filter(y=>y===positions[0]).length, width===320 ? 2 : 3);
      assert.ok(await page.locator('.fm-duel').evaluate(el=>{
        const [left,right] = [...el.querySelector('.fm-duel-row .fm-duel-sides').children].map(c=>c.getBoundingClientRect());
        return document.documentElement.scrollWidth<=innerWidth && left.right<=right.left && right.right<=innerWidth;
      }));
    }
    await page.locator('#game-pair').selectOption({label:'Gamma'});
    await page.getByText('Tie',{exact:true}).waitFor();
    assert.equal(await page.locator('.fm-duel-bar.tie i').first().evaluate(el=>el.style.width),'50%');
    await page.evaluate(()=>window.fmLanguage.switchTo('es-ES'));
    await admin.getByText('Administración',{exact:true}).waitFor();
    assert.equal(await toggle.isVisible(),false);
    await page.getByText('Empate',{exact:true}).waitFor();
    await page.getByText('7,25',{exact:true}).waitFor();
    await page.getByText('Duelos de la liga',{exact:true}).click();
    await page.locator('#game-pair option').filter({hasText:'Beta – Alpha'}).waitFor({state:'attached'});
    assert.equal(Number(await reads()),base);
    await page.getByText('Clasificación de la temporada',{exact:true}).click();
    await page.locator('#game-detail tbody tr').first().waitFor();
    assert.equal(Number(await reads()),base+1);
    await page.evaluate(()=>window.fmLanguage.switchTo('en'));
    await admin.click();
    await toggle.waitFor();
    assert.equal(Number(await reads()),base+1);
    await page.getByText('My duel',{exact:true}).click();
    await page.locator('#game-round').selectOption('old');
    await page.waitForFunction(()=>document.querySelector('#game-round')?.value==='old' &&
      document.querySelectorAll('.fm-duel-row').length===14 && Number(document.querySelector('#reads').textContent)===4);
    await admin.click();
    await toggle.click();
    await toggle.getByText('Enable Squad Duels',{exact:true}).waitFor();
    await page.evaluate(()=>window.fmLanguage.switchTo('es-ES'));
    await page.setViewportSize({width:320,height:740});
    await toggle.getByText('Activar Duelos de plantilla',{exact:true}).click();
    await toggle.getByText('Desactivar futuros sorteos de Duelos de plantilla',{exact:true}).waitFor();
    assert.equal(Number(await reads()),6);
    assert.ok(await toggle.evaluate(el=>el.getBoundingClientRect().right<=innerWidth));
    console.log('PASS Admin enable and disable in both languages, one read per saved change');
    console.log('PASS 320/1280 px, both squads, 14 rows, tie, ES/EN, 7.25, read counts 1 open / 0 rival and league / 1 standings / 1 history');
  } finally {await browser.close();}
})().catch(e=>{console.error(e.message);process.exitCode=1;});
