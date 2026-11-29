// Run alongside Rscript test/test_today_transfers.R --browser.
const assert = require('node:assert/strict');
const {chromium} = require(process.env.FUTMONDO_PLAYWRIGHT || 'playwright');
const {chooseLanguage} = require('./language_menu.cjs');

(async () => {
  const browser = await chromium.launch({executablePath: process.env.FUTMONDO_TEST_CHROMIUM,
    args: ['--no-sandbox']});
  try {
    for (const width of [360, 1440]) {
      const page = await browser.newPage({viewport: {width, height: 850}});
      await page.route('**/*', r => new URL(r.request().url()).hostname === '127.0.0.1' ? r.continue() : r.abort());
      await page.goto('http://127.0.0.1:39164/');
      const table = page.locator('#transfers-recent_transfers');
      const control = page.locator('.fm-language-control');
      const headers = table.locator('.rt-th [data-fm-msg]');
      const cells = index => table.locator('.rt-tbody .rt-tr').locator('.rt-td:nth-child(' + index + ')');
      await table.locator('.rt-tbody .rt-tr').first().waitFor();
      await chooseLanguage(control, 'es-ES');
      assert.deepEqual(await headers.allTextContents(), ['Fecha','Nombre','Precio','Comprador','Vendedor','Tipo']);
      await table.getByRole('combobox', {name:'Filas por página'}).selectOption('30');
      assert.deepEqual(new Set(await cells(6).allTextContents()), new Set([
        'Comprado a LigaRadar','Vendido a LigaRadar','Traspaso entre equipos','Compra por cláusula','Compraventa entre rivales'
      ]));
      assert.match((await cells(3).allTextContents()).join(' '), /19\.521\s*€/);
      assert.ok((await cells(2).allTextContents()).includes('Name'));
      assert.ok((await cells(4).allTextContents()).includes('Buyer'));
      assert.ok((await cells(5).allTextContents()).includes('Seller'));
      const countReads = async value => {
        await page.evaluate(n => Shiny.setInputValue('check_reads', n, {priority:'event'}), value);
        await page.waitForFunction(n => document.getElementById('history_reads')?.textContent === n + ' 1', value);
      };
      await countReads(1);
      const priceHeader = table.locator('.rt-th[aria-sort]').nth(2);
      assert.match(await priceHeader.getAttribute('aria-label'), /Precio/);

      const amounts = () => cells(3).evaluateAll(nodes => nodes.map(node => {
        const value = node.querySelector('[data-fm-money]')?.dataset.fmMoney;
        return value == null ? null : Number(value);
      }));
      const dateHeader = headers.nth(0);
      await dateHeader.click();
      const byTime = [19521,959999,2000000,0,999999].flatMap(n => [n,n,n]);
      assert.deepEqual(await amounts(), byTime.concat(null,null,null), 'source instants ascending');
      await dateHeader.click();
      assert.deepEqual(await amounts(), byTime.reverse().concat(null,null,null), 'source instants descending');
      await headers.nth(1).click();
      assert.deepEqual(await cells(2).allTextContents(), ['Alpha','Name','Zulu'].flatMap(n => Array(6).fill(n)));
      await priceHeader.click();
      const prices = [0,19521,959999,999999,2000000].flatMap(n => [n,n,n]);
      assert.deepEqual(await amounts(), prices.concat(null,null,null));
      await priceHeader.click();
      const descending = prices.reverse().concat(null,null,null);
      assert.deepEqual(await amounts(), descending);
      await chooseLanguage(control, 'en');
      assert.deepEqual(await headers.allTextContents(), ['Date','Name','Price','Buyer','Seller','Type']);
      assert.ok((await cells(6).allTextContents()).includes('Bought from LigaRadar'));
      assert.deepEqual(await amounts(), descending);
      assert.match((await cells(3).allTextContents()).join(' '), /€19,521/);
      await countReads(2);
      await page.close();
      console.log('PASS ' + width + 'px translated transfer headers and types, source date and price sorting, plain-name order and saved sort on language switch');
    }
  } finally { await browser.close(); }
})().catch(error => {console.error(error);process.exitCode=1;});
