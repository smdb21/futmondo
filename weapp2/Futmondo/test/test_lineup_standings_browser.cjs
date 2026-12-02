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
   await live.locator('.fm-lineup-layout').waitFor();
   assert.equal(await tabs.locator('li.active a').getAttribute('data-value'),'my_team');
   const counts=async()=>JSON.parse(await page.locator('#fixture_counts').innerText());
   const before=await counts();
   assert.equal(before.editor,0); // Default viewing must not hydrate the editor.
   const round=async(value)=>page.locator(`#lineup-browse_round input[value="${value}"]`).check();
   await round('r2');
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
   await modal.locator('.fm-lineup-layout').waitFor();
   assert.ok(await modal.locator('[data-player-id^="rival-"]').count()>0);
   await modal.locator('[id="classification-lineup_rounds"] button').filter({hasText:'Round 2'}).click();
   await modal.locator('#classification-lineup_round_title').getByText('Round 2',{exact:true}).waitFor();
   await modal.locator('.fm-lineup-close-shortcut button').click();
   await modal.waitFor({state:'hidden'});
   await page.waitForFunction(()=>document.activeElement?.dataset.teamId==='rival');
   await tabs.locator('a[data-value="general"]').click();
   await page.locator('#classification-round_range_slider').waitFor({state:'attached'});
   await page.waitForFunction(()=>document.querySelector('#classification-round_range_slider').closest('.shiny-input-container').getBoundingClientRect().height>0);
   await tabs.locator('a[data-value="my_team"]').click();
   await page.locator('#lineup-pitch').waitFor({state:'visible'});
   assert.equal(await page.locator('#lineup-pitch').innerText(),draft);
   await round('r2');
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
   assert.match(await page.locator('#lineup-history_pitch').innerText(),/Formación/);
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
