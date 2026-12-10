// Run against test/test_lineup_standings_browser.R. Entirely synthetic/offline.
const assert = require('node:assert/strict');
const path = require('node:path');
const {chromium} = require(path.join(process.env.FUTMONDO_TEST_NODE_MODULES || '/tmp/futmondo-awards-browser/node_modules', 'playwright-core'));
const {chooseLanguage} = require('./language_menu.cjs');
(async()=>{
 const browser=await chromium.launch({headless:true,executablePath:process.env.FUTMONDO_TEST_CHROMIUM || '/tmp/chromium',args:['--no-sandbox']});
 try {
  for(const width of [390,768,1440]) {
   const page=await browser.newPage({viewport:{width,height:900}}),errors=[];
   page.on('pageerror',e=>errors.push(e.message));
   await page.route('**/*',r=>new URL(r.request().url()).hostname==='127.0.0.1'?r.continue():r.abort());
   await page.goto(`http://127.0.0.1:${process.env.FUTMONDO_COMBINED_TEST_PORT || 8598}`);
   // The diagnostic JSON is test-only and must not create a long unbroken line.
   await page.locator('#fixture_counts').evaluate(n=>n.style.overflowWrap='anywhere');
   const tabs=page.locator('#lineup_standings_view');
   const live=page.locator('#lineup-live-pitch');
   await live.getByText('Total round points · 0',{exact:true}).waitFor();
   await live.getByText('Round in progress',{exact:true}).waitFor();
   assert.equal(await tabs.locator('li.active a').getAttribute('data-value'),'my_team');
   // Sample after the latest UI action, instead of comparing timer-driven snapshots.
   let sample = 0;
   const counts = async () => {
    const next = ++sample;
    await page.evaluate(n => Shiny.setInputValue('fixture_counter_sample', n), next);
    const result = await page.waitForFunction(n => {
     const counters = JSON.parse(document.querySelector('#fixture_counts').textContent);
     return counters.sample === n ? counters : null;
    }, next);
    const {sample: _, ...counters} = await result.jsonValue();
    return counters;
   };
   const before=await counts();
   assert.equal(before.editor,0); // Default viewing must not hydrate the editor.
   const round=async(value)=>page.locator(`#lineup-browse_round input[value="${value}"]`).check();
   await round('r2');
   const historyPitch = page.locator('#lineup-history_pitch');
   await historyPitch.getByText('Total round points · 20',{exact:true}).waitFor();
   await historyPitch.getByText('Round finished',{exact:true}).waitFor();
   await historyPitch.getByText('A later subround is pending',{exact:true}).waitFor();
   await round('r3');
   await page.locator('#lineup-history_pitch .fm-lineup-layout').waitFor();
   assert.equal(await page.locator('#lineup-save').isVisible(),false);
   assert.equal(await page.locator('#lineup-history_pitch').getByRole('button',{name:/Substitute /}).count(),0);
   await round('upcoming');
   await page.locator('#lineup-pitch .fm-lineup-layout').waitFor();
   await page.locator('#lineup-best').click();
   await page.waitForFunction(()=>document.querySelector('#lineup-pitch')?.textContent.includes('P.24'));
   const draft=await page.locator('#lineup-pitch').innerText();
   const roundsTab=tabs.locator('a[data-value="rounds"]');
   const start=Date.now();await roundsTab.click();
   const table=page.locator('#classification-classification_table');
   await table.getByRole('button',{name:'Rival Team',exact:true}).waitFor();
   const tabMs=Date.now()-start;
   await table.getByRole('button',{name:'Rival Team',exact:true}).click();
   const modal=page.locator('.modal');
   await modal.getByText('Total round points · -3',{exact:true}).waitFor();
   assert.ok(await modal.locator('[data-player-id^="rival-"]').count()>0);
   await modal.locator('[id="classification-lineup_rounds"] button').filter({hasText:'Round 2'}).click();
   await modal.locator('#classification-lineup_round_title').getByText('Round 2',{exact:true}).waitFor();
   await modal.getByText('Total round points · 16',{exact:true}).waitFor();
   await modal.getByText('Round finished',{exact:true}).waitFor();
   await modal.locator('.fm-lineup-close-shortcut button').click();
   await modal.waitFor({state:'hidden'});
   await page.waitForFunction(()=>document.activeElement?.dataset.teamId==='rival');
   await tabs.locator('a[data-value="general"]').click();
   await page.locator('#classification-round_range_slider').waitFor({state:'attached'});
   await page.waitForFunction(()=>document.querySelector('#classification-round_range_slider').closest('.shiny-input-container').getBoundingClientRect().height>0);
   const movements = table.locator('.fm-standings-movement');
   await movements.first().waitFor();
   assert.deepEqual(await movements.locator('[aria-hidden="true"]').allTextContents(), ['↑1','↓1']);
   assert.match(await movements.first().getAttribute('title'), /Positions gained since the previous round: 1/);
   if (width === 390) {
    const formerTeam = value => page.evaluate(value => Shiny.setInputValue('fixture_former_team', value), value);
    await formerTeam(true);
    await page.waitForFunction(() => document.querySelector('.fm-standings-movement [aria-hidden]')?.textContent === '↑');
    assert.deepEqual(await movements.locator('[aria-hidden="true"]').allTextContents(), ['↑','↓']);
    await formerTeam(false);
    await page.waitForFunction(() => document.querySelector('.fm-standings-movement [aria-hidden]')?.textContent === '↑1');
   }
   const status = page.locator('#classification-classification_status');
   await status.getByText('Position (round 2)', {exact:true}).waitFor({state:'attached'});
   await status.locator('summary').click();
   const noticeText = async () => (await status.innerText()).replace(/\s+/g, ' ');
   for (const expected of [
     'Arrows show movement since the previous round.',
     'Point bonuses include installments credited so far for round 5. Final round bonuses are pending for round 5.',
     'Some bonus totals lack complete historical evidence: Position (round 2)',
     'Bonus totals use saved calculations from 2026-12-06 23:23 UTC',
     'Showing saved round standings while background sync checks for updates.',
   ]) assert.ok((await noticeText()).includes(expected), expected);
   const beforeLanguage = await counts();
   await chooseLanguage(page.locator('.fm-language-control'),'es-ES');
   assert.match(await movements.last().getAttribute('title'), /Puestos perdidos desde la jornada anterior: 1/);
   for (const expected of [
     'Las flechas indican el cambio desde la jornada anterior.',
     'Las primas por puntos incluyen los pagos parciales ya abonados de la jornada 5. Quedan pendientes las primas definitivas de la jornada 5.',
     'Faltan datos históricos para calcular algunas primas: Posición (jornada 2)',
     'El total de primas se basa en los cálculos guardados del 2026-12-06 23:23 UTC',
     'Se muestra la clasificación guardada de las jornadas mientras se buscan actualizaciones en segundo plano.',
   ]) assert.ok((await noticeText()).includes(expected), expected);
   assert.deepEqual(await counts(), beforeLanguage);
   assert.ok(await page.evaluate(()=>document.documentElement.scrollWidth<=innerWidth+1),'No overflow with translated notices open');
   await chooseLanguage(page.locator('.fm-language-control'),'en');
   assert.match(await noticeText(),/Position \(round 2\)/);
   await tabs.locator('a[data-value="my_team"]').click();
   await page.locator('#lineup-pitch').waitFor({state:'visible'});
   assert.equal(await page.locator('#lineup-pitch').innerText(),draft);
   await round('r3');
   await page.locator('#lineup-history_pitch .fm-lineup-layout').waitFor();
   await page.evaluate(()=>Shiny.setInputValue('fixture_delayed',true,{priority:'event'}));
   await round('r1');
   await page.locator('#lineup-history_pitch').getByText('Loading…',{exact:true}).waitFor();
   await tabs.locator('a[data-value="general"]').click();
   await page.evaluate(()=>Shiny.setInputValue('fixture_delayed',false,{priority:'event'}));
   await tabs.locator('a[data-value="my_team"]').click();
   await page.locator('#lineup-history_pitch .fm-lineup-layout').waitFor();
   await chooseLanguage(page.locator('.fm-language-control'),'es-ES');
   assert.match(await tabs.innerText(),/Mi equipo/);assert.match(await tabs.innerText(),/Jornadas/);assert.match(await tabs.innerText(),/General/);
   assert.match(await page.locator('#lineup-browse_round').innerText(),/Próxima jornada/);
   const spanishPitch = page.locator('#lineup-history_pitch');
   assert.match(await spanishPitch.innerText(),/Formación/);
   await spanishPitch.getByText('Puntos totales de la jornada · 0',{exact:true}).waitFor();
   await spanishPitch.getByText('Jornada finalizada',{exact:true}).waitFor();
   await tabs.locator('a[data-value="rounds"]').click();
   await table.getByRole('button',{name:'Rival Team',exact:true}).waitFor();
   assert.match(await table.innerText(),/Puntos/i);
   await chooseLanguage(page.locator('.fm-language-control'),'en');
   assert.match(await tabs.innerText(),/My team/);
   assert.ok(await page.evaluate(()=>document.documentElement.scrollWidth<=innerWidth+1),'No horizontal page overflow');
   await page.screenshot({path:`/tmp/lineup-standings-${width}.png`,fullPage:true});
   const after=await counts();assert.equal(after.submits,0);
   assert.deepEqual(errors,[]);
   console.log(`PASS ${width}px: current/past/upcoming, Optimize draft retention, rival dialog, General, delayed reads, EN/ES; standings tab ${tabMs}ms; counters ${JSON.stringify(after)}`);
   await page.close();
  }
 } finally {await browser.close();}
})().catch(e=>{console.error(e);process.exit(1)});
