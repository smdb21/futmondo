// Run against Rscript test/test_live_substitution.R --browser.
const assert = require('node:assert/strict');
const path = require('node:path');
const { chromium } = require(path.join(process.env.FUTMONDO_TEST_NODE_MODULES || '/tmp/futmondo-review-tools/node_modules', 'playwright'));
(async () => {
  const browser = await chromium.launch({headless:true,executablePath:process.env.FUTMONDO_TEST_CHROMIUM || undefined,args:['--no-sandbox']});
  try {
    const url = 'http://127.0.0.1:' + (process.env.FUTMONDO_LIVE_TEST_PORT || '8597');
    for (const width of [390,1440]) {
      const page = await browser.newPage({ viewport:{width,height:900} });
      await page.route('**/*',r => new URL(r.request().url()).hostname==='127.0.0.1' ? r.continue() : r.abort());
      await page.goto(url);
      await page.getByText('Current round',{exact:true}).click();
      const live = page.locator('#lineup-live-pitch');
      await live.locator('.fm-lineup-layout').waitFor();
      assert.ok(await live.evaluate(n=>n.scrollWidth <= n.clientWidth+1));
      async function checkLocks(pitch) {
        assert.equal(await pitch.locator('.fm-lineup-empty .fm-xi-badge').count(),0);
        for (const name of ['Started','Locked reserve']) {
          const tile = pitch.locator(`[data-player-id="${name}"]`);
          assert.equal(await tile.getByRole('img',{name:'Substitutions locked'}).innerText(),'🔒');
          assert.equal(await tile.getByRole('button',{name:/^Substitute /}).count(),0);
        }
        const preKickoff = pitch.locator('[data-player-id="Locked"]');
        assert.equal(await preKickoff.locator('.fm-lineup-lock').count(),0);
        assert.equal(await preKickoff.getByRole('button',{name:'Substitute Locked',exact:true}).count(),1);
        const unknown = pitch.locator('[data-player-id="Unknown"]');
        assert.equal(await unknown.locator('.fm-lineup-lock,[data-event],.fm-xi-badge').count(),0);
        assert.doesNotMatch(await pitch.innerText(),/Club XI not checked|Locked by Futmondo|Match has started|Fixture (status unconfirmed|unavailable)|No eligible substitute/);
      }
      await checkLocks(live);
      if(width===390){
        assert.equal((await page.locator('#xi_checks').innerText()).trim(),'0');
        await page.setViewportSize({width:320,height:900});
        const checks = live.locator('.fm-club-xi-checks');
        // Only the fantasy reserve belongs to fixture2.
        await checks.getByRole('button',{name:/Check starting lineups two vs another/}).waitFor();
        const timer = checks.locator('.fm-browser-countdown');
        const waiting = checks.getByRole('timer',{name:/Lineup check opens at .*Real Madrid vs Deportivo Alavés/});
        await waiting.click();
        assert.match(await waiting.innerText(),/Lineup check opens in/);
        assert.equal(await checks.getByRole('button',{name:/Real Madrid vs Deportivo Alavés/}).count(),0);
        // Even a stale or manually delivered click must stop before the request adapter.
        await live.getByRole('button',{name:'Substitute Forward'}).evaluate(node=>{
          const {key}=JSON.parse(node.dataset.event);
          Shiny.setInputValue(node.dataset.input,{key,kind:'club_xi',fixture:'fixture1'},{priority:'event'});
        });
        await page.waitForFunction(()=>document.querySelector('#xi_attempted').textContent.trim()==='TRUE');
        assert.equal((await page.locator('#xi_checks').innerText()).trim(),'0');
        const first = await timer.innerText();
        assert.match(first,/^\d{2}:\d{2}$/);
        assert.equal(await checks.locator('summary,.fm-xi-badge').count(),0);
        const field = live.locator('[data-player-id="Forward"]');
        assert.equal(await field.locator('.fm-xi-badge,[popover]').count(),0);
        assert.ok(await checks.evaluate(n=>n.scrollWidth<=n.clientWidth+1));
        await page.waitForFunction(value=>{
          const node=document.querySelector('#lineup-live-pitch .fm-browser-countdown');
          return node && node.textContent!==value;
        },first);
        const ready = checks.getByRole('button',{name:'Check starting lineups Real Madrid vs Deportivo Alavés',exact:true});
        await ready.waitFor();
        assert.match(await ready.innerText(),/Check starting lineups\s+Real Madrid vs Deportivo Alavés/);
        assert.ok(await ready.evaluate(n=>n.scrollWidth<=n.clientWidth+1 && n.getBoundingClientRect().right<=innerWidth));
        await field.getByRole('button',{name:'Forward · Club XI unconfirmed'}).click();
        const info = field.getByRole('dialog');
        await info.waitFor();
        assert.match(await info.innerText(),/Club XI check available/);
        assert.ok(await info.evaluate(n=>n.getBoundingClientRect().right<=innerWidth));
        assert.equal((await page.locator('#xi_checks').innerText()).trim(),'0');
        await info.getByRole('button',{name:'Close'}).click();
        assert.equal((await page.locator('#xi_checks').innerText()).trim(),'0');
        await page.setViewportSize({width,height:900});
        await ready.click();
        await page.waitForFunction(()=>document.querySelector('#xi_checks').textContent.trim()==='1');
        const benchStarter = live.locator('.fm-lineup-bench [data-player-id="Reserve"]');
        assert.equal(await benchStarter.getByRole('button',{name:'Reserve · Confirmed starter'}).innerText(),'✓');
        const benched = field.getByRole('button',{name:'Forward · On club bench'});
        await benched.click();
        await field.getByRole('dialog').getByText('On club bench',{exact:true}).waitFor();
        await page.keyboard.press('Escape');
        await live.getByRole('button',{name:'Substitute Forward'}).click();
        await live.getByRole('button',{name:'Reserve',exact:true}).click();
        const confirm = live.getByRole('button',{name:'Confirm substitution'});
        await confirm.waitFor();
        assert.match(await live.innerText(),/Round 8 · Forward out, Reserve in. Locks/);
        assert.match(await page.locator('#counts').innerText(),/^0 0 0 /);
        await confirm.evaluate(n=>{n.click();n.click()});
        await live.getByRole('button',{name:'Check official lineup'}).click();
        await live.getByText('Substitution verified.').waitFor();
        await live.getByRole('button',{name:'Retry saving the observed lineup'}).click();
        await page.waitForFunction(()=>/^5 1 2 /.test(document.querySelector('#counts').textContent));
      }
      await live.locator('.fm-lineup-pitch [data-player-id="Reserve"]').waitFor();
      await page.getByRole('tab',{name:'Classification',exact:true}).click();
      await page.getByRole('button',{name:'My team',exact:true}).click();
      const modal = page.locator('.modal');
      await modal.locator('.fm-lineup-pitch [data-player-id="Reserve"]').waitFor();
      await checkLocks(modal);
      const starter = modal.locator('.fm-lineup-pitch [data-player-id="Reserve"]');
      assert.equal(await starter.getByRole('button',{name:'Reserve · Confirmed starter'}).innerText(),'✓');
      await starter.getByRole('button',{name:'Reserve · Confirmed starter'}).click();
      const details = starter.getByRole('dialog');
      await details.getByText('Confirmed starter',{exact:true}).waitFor();
      await details.getByRole('button',{name:'Close'}).click();
      await modal.getByRole('button',{name:'Substitute Reserve'}).waitFor();
      assert.ok(await modal.locator('.fm-lineup-layout').evaluate(n=>n.scrollWidth<=n.clientWidth+1));
      assert.match(await page.locator('#counts').innerText(),/^5 1 2 /);
      if(width===1440){
        await modal.getByRole('button',{name:'Substitute Reserve'}).click();
        await modal.getByRole('button',{name:'Forward',exact:true}).click();
        await modal.getByRole('button',{name:'Confirm substitution'}).click();
        await modal.getByText('Substitution verified.').waitFor();
        await modal.getByRole('button',{name:'Close lineup'}).click();
        await page.getByRole('tab',{name:'Lineup',exact:true}).click();
        await live.locator('.fm-lineup-pitch [data-player-id="Forward"]').waitFor();
        assert.match(await page.locator('#counts').innerText(),/^9 2 3 /);
      }
      console.log('PASS',width,'px, both views, source reads/writes/store attempts/DB reads',await page.locator('#counts').innerText());
      assert.equal((await page.locator('#xi_checks').innerText()).trim(),'1');
      await page.close();
    }
  } finally { await browser.close(); }
})().catch(e=>{console.error(e);process.exitCode=1});
