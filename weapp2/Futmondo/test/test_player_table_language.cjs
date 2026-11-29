// Run with test/test_player_table_sticky_browser.R --language. The fixture blocks external I/O.
const assert = require('node:assert/strict');
const {chooseLanguage} = require('./language_menu.cjs');
const { chromium } = require(process.env.FUTMONDO_PLAYWRIGHT || 'playwright');

(async () => {
  const browser = await chromium.launch({executablePath: process.env.FUTMONDO_TEST_CHROMIUM,
    args: ['--no-sandbox']});
  try {
    for (const width of [360, 1440]) {
      const page = await browser.newPage({viewport: {width, height: 840}});
      const errors = [];
      page.on('pageerror', error => errors.push(error.message));
      await page.route('**/*', route => new URL(route.request().url()).hostname === '127.0.0.1'
        ? route.continue() : route.abort());
      await page.goto('http://127.0.0.1:' + (process.env.FUTMONDO_STICKY_TEST_PORT || 3917));
      const table = page.locator('#fixture-players_table');
      await table.locator('.rt-tr .fm-player-name').first().waitFor();
      const control = page.locator('.fm-language-control:visible');
      await chooseLanguage(control, 'es-ES');
      const header = text => table.locator('.rt-th').getByText(text, {exact: true});
      for (const label of ['Nombre', 'Posición', 'Media de las últimas 5 jornadas',
        'Media de las últimas 5 jornadas / valor de mercado (M€)',
        'Media de las últimas 5 jornadas × variación (M€)', 'Posición principal',
        'Posición secundaria', 'Partidos jugados']) await header(label).waitFor();
      const nameSort = table.getByRole('columnheader', {name:'Ordenar por Nombre', exact:true});
      await table.getByRole('textbox', {name:'Filtrar por Nombre', exact:true}).waitFor();
      await page.locator('#fixture-filters summary').click();

      const filter = id => page.locator('#fixture-' + id + '_filter');
      const chip = id => filter(id).locator('..').locator('.selectize-input [data-value]').first();
      const option = (id, value) => filter(id).locator('..').locator('.selectize-dropdown [data-value="' + value + '"]');
      const open = id => filter(id).locator('..').locator('.selectize-input').click();
      assert.equal(await chip('club').innerText(), 'Todos los clubes');
      assert.equal(await chip('position').innerText(), 'Todos');
      await open('team');
      assert.equal(await option('team','Free').innerText(), 'Jugadores libres');
      assert.equal(await option('team','team:owner').innerText(), 'Free agents');
      await option('team','Free').click();
      await page.waitForFunction(() => document.querySelectorAll('#fixture-players_table .rt-tbody .rt-tr:not(.-padRow)').length === 6);
      await open('club');
      const club = await filter('club').evaluate(el => Object.keys(el.selectize.options)
        .find(value => value !== 'All' && el.selectize.options[value].label === 'All clubs'));
      assert.ok(club);
      assert.equal(await option('club',club).innerText(), 'All clubs');
      assert.equal(await filter('club').evaluate(el => el.selectize.search('todos los clubes').items[0].id), 'All');
      await filter('club').evaluate(el => el.selectize.close());
      assert.equal(await filter('team').evaluate(el => el.selectize.search('jugadores libres').items[0].id), 'Free');
      await nameSort.click();
      const sort = await nameSort.getAttribute('aria-sort');
      assert.notEqual(sort, 'none');
      await chooseLanguage(control, 'en');
      assert.equal(await chip('team').innerText(), 'Free agents');
      assert.equal(await filter('team').inputValue(), 'Free');
      assert.equal(await table.getByRole('columnheader',{name:'Sort Name',exact:true}).getAttribute('aria-sort'), sort);
      assert.equal(await chip('club').innerText(), 'All clubs');
      await chooseLanguage(control, 'es-ES');
      await page.locator('#fixture-recent_games_n').fill('1');
      await page.locator('#fixture-recent_games_n').press('Tab');
      await header('Media de la última jornada').waitFor();
      await header('Media de la última jornada / valor de mercado (M€)').waitFor();
      assert.equal(await chip('team').innerText(), 'Jugadores libres');
      assert.deepEqual(errors, []);
      console.log('PASS ' + width + 'px: bilingual headers, sort/filter labels, selectors, lookup, names and live round count');
      await page.close();
    }
  } finally { await browser.close(); }
})().catch(error => {console.error(error); process.exitCode = 1;});
