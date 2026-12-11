// Start test/test_lineup_browser.R with FUTMONDO_EDITOR_LANGUAGE_FIXTURE=true.
const assert = require('node:assert/strict');
const path = require('node:path');
const {chooseLanguage} = require('./language_menu.cjs');
const {chromium} = require(path.join(process.env.FUTMONDO_TEST_NODE_MODULES || '/tmp/futmondo-review-tools/node_modules', 'playwright'));

(async () => {
  const browser = await chromium.launch({executablePath:process.env.FUTMONDO_TEST_CHROMIUM, args:['--no-sandbox'], headless:true});
  try {
    let previousWrites = 0;
    for (const width of [320, 390, 1440]) {
      const page = await browser.newPage({viewport:{width, height:900}});
      const errors = [];
      page.on('pageerror', error => errors.push(error.message));
      await page.route('**/*', route => new URL(route.request().url()).hostname === '127.0.0.1' ? route.continue() : route.abort());
      await page.goto('http://127.0.0.1:' + (process.env.FUTMONDO_EDITOR_TEST_PORT || '8542'));
      const control = page.locator('.fm-language-control');
      const labels = [
        ['#lineup-coach_status', 'Coach already hired', 'El entrenador ya está contratado'],
        ['#lineup-heading', 'Next scheduled round 6 · Lineup deadline', 'Próxima jornada programada: 6 · Cierre de alineaciones:'],
        ['#lineup-save_control', 'A selected player is no longer in your squad', 'Uno de los jugadores seleccionados ya no está en tu plantilla'],
        ['#lineup-expected_points', 'missing average for 2 starters', 'falta la media de 2 titulares'],
        ['#lineup-formation option[value="5-2-3"]', '5-2-3 (locked)', '5-2-3 (bloqueada)'],
        ['#lineup-starter_1 .fm-lineup-label', 'Empty position', 'Puesto vacío'],
      ];
      const verify = async spanish => {
        for (const [selector, en, es] of labels) {
          await page.waitForFunction(([selector, text]) => document.querySelector(selector)?.textContent.includes(text), [selector, spanish ? es : en]);
        }
      };
      const players = () => page.locator('.fm-lineup-player').evaluateAll(nodes => nodes.map(node => node.dataset.playerId));
      await verify(false);
      await page.waitForFunction(n => Number(document.querySelector('#fixture_counts').textContent.split('/')[3]) > n, previousWrites);
      const counters = await page.locator('#fixture_counts').textContent();
      previousWrites = Number(counters.split('/')[3]);
      const deadline = (await page.locator('#lineup-heading').textContent()).match(/\d{2}\/\d{2}\/\d{4} \d{2}:\d{2} \w+/)?.[0];
      const draft = await players();
      assert.ok(deadline);
      await chooseLanguage(control, 'es-ES');
      await verify(true);
      assert.ok((await page.locator('#lineup-heading').textContent()).includes(deadline));
      assert.equal(await page.locator('#lineup-save').isDisabled(), true);
      assert.equal(await page.locator('#lineup-captain').inputValue(), '');
      const captains = await page.locator('#lineup-captain').evaluate(node =>
        Object.keys(node.selectize.options).filter(Boolean).sort());
      assert.deepEqual(captains, ['p1', 'p10', 'p11', 'p12', 'p3', 'p4', 'p5', 'p6', 'p9']);
      assert.equal(await page.locator('.shiny-output-error').count(), 0);
      assert.equal(await page.locator('#lineup-starter_1 .fm-lineup-label').getAttribute('title'), 'Puesto vacío');
      assert.deepEqual(await players(), draft);
      assert.ok(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth));
      await chooseLanguage(control, 'en');
      await verify(false);
      assert.equal(await page.locator('#fixture_counts').textContent(), counters);
      assert.deepEqual(errors, []);
      console.log('PASS English/Spanish lineup labels, draft, deadline and I/O at ' + width + 'px');
      await page.close();
    }
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
