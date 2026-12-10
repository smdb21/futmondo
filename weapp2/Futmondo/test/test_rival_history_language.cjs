// Run alongside Rscript test/test_rival_summary_browser_app.R --language.
const assert = require('node:assert/strict');
const {chooseLanguage} = require('./language_menu.cjs');
const {chromium} = require(process.env.FUTMONDO_PLAYWRIGHT || 'playwright');

(async () => {
  const browser = await chromium.launch({executablePath: process.env.FUTMONDO_TEST_CHROMIUM,
    args: ['--no-sandbox']});
  try {
    for (const width of [360, 1440]) {
      const page = await browser.newPage({viewport: {width, height: 840}});
      const errors = [];
      page.on('pageerror', e => errors.push(e.message));
      await page.route('**/*', route => new URL(route.request().url()).hostname === '127.0.0.1'
        ? route.continue() : route.abort());
      await page.goto(process.env.FUTMONDO_TEST_URL || 'http://127.0.0.1:8497');
      await page.waitForFunction(() => window.Shiny?.shinyapp?.$socket?.readyState === 1);
      const control = page.locator('.fm-language-control:visible');
      await chooseLanguage(control, 'es-ES');
      await page.locator('a[data-value="rivals"]').evaluate(link => link.click());
      await page.evaluate(() => Shiny.setInputValue('rivals-fixture_ready', true));
      await page.locator('#rivals-league_finances_table').getByRole('button', {name:'Alpha'}).click();
      await page.getByText('Historial de operaciones y finanzas', {exact:true}).waitFor();
      await page.getByText('Equipo actual', {exact:true}).waitFor();
      const investment = page.locator('.rivals-summary-grid .box').filter({
        has: page.locator('[data-fm-msg="ui.squad_investment"]')
      });
      await investment.getByText('Compras: 50.000.136 €', {exact:true}).waitFor();
      await investment.getByText('Ventas: 40.000.000 €', {exact:true}).waitFor();
      assert.ok(await investment.evaluate(card => card.scrollWidth <= card.clientWidth + 2));
      const table = page.locator('#rivals-rival_transactions_table');
      const size = table.getByRole('combobox', {name:'Filas por página'});
      await size.waitFor();
      const label = table.locator('.rt-page-size');
      const info = table.locator('.rt-page-info');
      const wrapper = () => label.evaluate(el => Array.from(el.childNodes)
        .map(node => node.nodeType === Node.TEXT_NODE ? node.data : '[' + node.value + ']').join(''));
      assert.equal(await wrapper(), 'Mostrar [15] filas');
      await table.getByRole('button', {name:'Página siguiente'}).click();
      await table.getByText(/^Filas 16–/).waitFor();
      const nextPage = await info.textContent();
      await chooseLanguage(control, 'en');
      await investment.getByText('Spent: €50,000,136', {exact:true}).waitFor();
      await investment.getByText('Sales: €40,000,000', {exact:true}).waitFor();
      await table.getByText(/^16–\d+ of \d+ rows$/).waitFor();
      assert.equal(await wrapper(), 'Show [15]');
      await chooseLanguage(control, 'es-ES');
      assert.equal(await info.textContent(), nextPage);
      await size.selectOption('30');
      await table.getByText(/^Filas 1–/).waitFor();
      await table.getByText('Once ideal · Jornada 13', {exact:true}).waitFor();
      await table.getByText('Prima por once ideal', {exact:true}).waitFor();
      assert.ok(await table.locator('.fm-bonus-icon[title="Prima por once ideal"]').count());
      await chooseLanguage(control, 'en');
      await table.getByText('Best XI · Round 13', {exact:true}).waitFor();
      assert.equal(await wrapper(), 'Show [30]');
      assert.deepEqual(errors, []);
      await page.close();
      console.log('PASS ' + width + 'px: selected rival, rewards, tooltips, rows and pagination across languages');
    }
  } finally { await browser.close(); }
})().catch(error => {console.error(error); process.exitCode = 1;});
