// Start Rscript test/test_account_summary_browser_app.R. Uses synthetic data only.
const assert = require('node:assert/strict');
const { chromium } = require(process.env.FUTMONDO_PLAYWRIGHT ||
  (process.env.FUTMONDO_TEST_NODE_MODULES || '/tmp/futmondo-review-tools/node_modules') + '/playwright');

const url = `http://127.0.0.1:${process.env.FUTMONDO_SUMMARY_TEST_PORT || 3892}/`;
const moduleId = 'players_in_teams-players_table_in_teams';
const tableId = moduleId + '-players_table';

(async () => {
  const browser = await chromium.launch({headless: true,
    executablePath: process.env.FUTMONDO_TEST_CHROMIUM || undefined, args: ['--no-sandbox']});
  try {
    for (const width of [1440, 390]) {
      const page = await browser.newPage({viewport: {width, height: 1000}});
      try {
        const errors = [];
        page.on('pageerror', error => errors.push(error.message));
        await page.addInitScript(() => localStorage.setItem('fm-language', 'es-ES'));
        await page.route('**/*', route =>
          route.request().url().startsWith(url) ? route.continue() : route.abort());
        await page.goto(url);
        await page.waitForFunction(() => window.Shiny?.shinyapp?.$socket?.readyState === 1);
        await page.locator('#login-open_login').click();
        await page.locator('#login-user_name').fill('offline@example.invalid');
        await page.locator('#login-password').fill('fixture');
        await page.locator('#login-password').blur();
        await page.locator('#login-login_button').click();
        await page.waitForFunction(() => Shiny.shinyapp.$inputValues.selected_league === 'champ');
        await page.locator('.sidebar-menu a[data-value="yourteam"]').evaluate(link => link.click());

        const table = page.locator('#' + tableId);
        const rows = table.locator('.rt-tbody .fm-player-name');
        const expectRows = count => page.waitForFunction(
          ({tableId, count}) => document.getElementById(tableId)
            ?.querySelectorAll('.rt-tbody .fm-player-name').length === count, {tableId, count});
        await expectRows(17);
        await page.locator('#' + moduleId + '-filters summary').click();
        const clear = page.getByRole('button', {name: 'Restablecer filtros'});
        const owner = table.getByRole('textbox', {name: 'Filtrar por Usuario', exact: true});
        const search = table.locator('.rt-search');

        // The owner field sits outside the initial horizontal viewport.
        await owner.fill('No matching owner');
        await expectRows(0);
        assert.equal(await page.evaluate(id => Reactable.getState(id).data.length, tableId), 17);
        await page.waitForFunction(id => Reactable.getState(id).sortedData.length === 0, tableId);
        await table.getByText('No se han encontrado filas', {exact: true}).waitFor({state: 'attached'});
        await clear.click();
        await expectRows(17);
        assert.equal(await owner.inputValue(), '');

        await search.fill('Player 17');
        await expectRows(1);
        assert.equal((await rows.first().innerText()).trim(), 'Player 17');
        await clear.click();
        await expectRows(17);
        assert.equal(await search.inputValue(), '');

        for (const field of [owner, search]) {
          assert.equal(await field.getAttribute('autocomplete'), 'off');
          assert.equal(await field.getAttribute('data-lpignore'), 'true');
        }
        // Rebuilding the widget for a real filter change keeps the input hints.
        await page.locator('#' + moduleId + '-club_filter').evaluate(select => {
          const control = select.selectize;
          const club = Object.values(control.options).find(option => option.label === 'Club A');
          control.setValue(club.value);
        });
        await expectRows(6);
        assert.equal(await owner.getAttribute('data-lpignore'), 'true');
        await clear.click();
        await expectRows(17);

        await page.evaluate(() => fmLanguage.switchTo('en'));
        await table.getByRole('textbox', {name: 'Filter User', exact: true}).waitFor();
        const elapsed = Date.now();
        await page.locator('#' + moduleId + '-active_clause_filter').check();
        await page.locator('#' + moduleId + '-active_clause_filter').uncheck();
        await expectRows(17);
        await page.waitForFunction(id => Shiny.shinyapp.$inputValues[id] === false,
          moduleId + '-active_clause_filter');
        assert.equal(await rows.count(), 17);
        assert.deepEqual(errors, []);
        console.log(`PASS ${width}px: Spanish and English squad, offscreen filter and search reset, 17 rows after toggling clauses (${Date.now() - elapsed}ms)`);
      } finally { await page.close(); }
    }
  } finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
