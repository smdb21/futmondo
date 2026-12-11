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
      const page = await browser.newPage({viewport:{width, height:900}, hasTouch:width < 768});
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

      const badge = slot => page.locator('#lineup-starter_' + slot + ' + .fm-lineup-player-info');
      const tooltip = page.getByRole('tooltip');
      const inspect = async (slot, text) => {
        const marker = badge(slot);
        if (width < 768) await marker.tap();
        else await marker.focus();
        await tooltip.waitFor();
        assert.match(await tooltip.innerText(), text);
        const bounds = await tooltip.boundingBox();
        assert.ok(bounds.x >= 0 && bounds.x + bounds.width <= width);
        await page.keyboard.press('Escape');
        await tooltip.waitFor({state:'detached'});
      };
      await inspect(3, /Player 9 is ready to play at Midfielder/);
      const place = async (slot, player) => {
        await page.locator('#lineup-starter_' + slot).click();
        await page.locator('.modal .fm-lineup-choice[data-player-id="' + player + '"]').click();
        await page.locator('.modal').waitFor({state:'detached'});
      };
      await place(1, 'p22');
      await inspect(1, /red-card status for Player 22/);
      await place(2, 'p24');
      await inspect(2, /Player 24 is listed as injured/);
      await place(7, 'p23');
      await badge(7).locator('.fm-lineup-position-alert').waitFor();
      await badge(7).locator('.fm-status-card-pair').waitFor();
      await inspect(7, /out of position at Defender.+0 points.+two-yellow-card status for Player 23/);
      await page.locator('#lineup-captain').evaluate(node => node.selectize.setValue('p9'));
      await page.locator('#lineup-save:enabled').waitFor();
      assert.equal(await page.locator('#lineup-picker_error').count(), 0);
      await chooseLanguage(control, 'es-ES');
      await inspect(7, /fuera de posición como Defensa.+0 puntos.+dos tarjetas amarillas para Player 23/);
      await inspect(1, /tarjeta roja para Player 22/);
      await inspect(2, /Player 24 tiene una lesión/);
      await inspect(3, /Player 9 está en condiciones de jugar como Centrocampista/);
      assert.equal(await page.locator('#fixture_counts').textContent(), counters);
      assert.deepEqual(errors, []);
      console.log('PASS bilingual lineup warnings, ready status, touch/focus controls and unchanged I/O at ' + width + 'px');
      await page.close();
    }
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
