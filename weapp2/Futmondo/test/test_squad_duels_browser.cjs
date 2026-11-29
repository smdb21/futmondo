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
    assert.equal(base,1);
    assert.equal(await page.locator('.fm-duel-row').count(),14);
    assert.equal(await page.locator('.fm-duel h3').first().innerText(),'Alpha');
    for (const width of [320,1280]) {
      await page.setViewportSize({width,height:780});
      assert.ok(await page.locator('.fm-duel').evaluate(el=>{
        const [left,right] = [...el.querySelector('.fm-duel-row .fm-duel-sides').children].map(c=>c.getBoundingClientRect());
        return document.documentElement.scrollWidth<=innerWidth && left.right<=right.left && right.right<=innerWidth;
      }));
    }
    await page.locator('#game-pair').selectOption({label:'Gamma'});
    await page.getByText('Tie',{exact:true}).waitFor();
    assert.equal(await page.locator('.fm-duel-bar.tie i').first().evaluate(el=>el.style.width),'50%');
    await page.evaluate(()=>window.fmLanguage.switchTo('es-ES'));
    await page.getByText('Empate',{exact:true}).waitFor();
    await page.getByText('7,25',{exact:true}).waitFor();
    await page.getByText('Duelos de la liga',{exact:true}).click();
    await page.locator('#game-pair option').filter({hasText:'Beta – Alpha'}).waitFor({state:'attached'});
    assert.equal(Number(await reads()),base);
    await page.getByText('Clasificación de la temporada',{exact:true}).click();
    await page.locator('#game-detail tbody tr').first().waitFor();
    assert.equal(Number(await reads()),base+1);
    await page.evaluate(()=>window.fmLanguage.switchTo('en'));
    await page.getByText('My duel',{exact:true}).click();
    await page.locator('#game-round').selectOption('old');
    await page.waitForFunction(()=>document.querySelector('#game-round')?.value==='old' &&
      document.querySelectorAll('.fm-duel-row').length===14 && Number(document.querySelector('#reads').textContent)===4);
    console.log('PASS 320/1280 px, both squads, 14 rows, tie, ES/EN, 7.25, read counts 1 open / 0 rival and league / 1 standings / 1 history');
  } finally {await browser.close();}
})().catch(e=>{console.error(e.message);process.exitCode=1;});
