// Run against the offline full-app and player-offer fixtures.
const assert = require('node:assert/strict');
const {chooseLanguage} = require('./language_menu.cjs');
const {chromium} = require(process.env.FUTMONDO_PLAYWRIGHT || 'playwright');

(async () => {
  const browser = await chromium.launch({args: ['--no-sandbox'],
    executablePath: process.env.FUTMONDO_TEST_CHROMIUM || undefined});
  try {
    const pages = [];
    const errors = [];
    for (const width of [1440, 360]) {
      const page = await browser.newPage({viewport: {width, height: 800}});
      await page.route('**/*', route => new URL(route.request().url()).hostname === '127.0.0.1'
        ? route.continue() : route.abort());
      page.on('pageerror', error => errors.push(error.stack));
      await page.goto('http://127.0.0.1:38765/');
      await page.locator('#login-open_login').waitFor();
      const language = page.locator('.main-header .fm-language');
      const button = await language.boundingBox();
      const theme = await page.locator('#fm-theme-toggle').boundingBox();
      assert.ok(width - button.x - button.width <= 16 && button.x + button.width <= width,
        'The login language button sits at the right edge of the top bar');
      assert.ok(theme.x + theme.width <= button.x && Math.abs(theme.y - button.y) < 8,
        'The theme button fits beside the language button');
      await language.click();
      const panel = page.locator('.main-header .fm-language-options');
      const menu = await panel.boundingBox();
      assert.ok(menu.x >= 0 && Math.abs(menu.x + menu.width - button.x - button.width) <= 1,
        'Language choices open inward and align with the button');
      await page.keyboard.press('Escape');
      pages.push(page);
    }
    const [english, spanish] = pages;
    await chooseLanguage(spanish.locator('.main-header .fm-language-control'), 'es-ES');
    await spanish.getByRole('heading', {name: 'Bienvenid@ a Liga Radar'}).waitFor();
    await english.getByRole('heading', {name: 'Welcome to LigaRadar'}).waitFor();
    for (const page of pages) {
      await page.locator('#login-open_login').click();
      await page.locator('#login-user_name').fill('offline@example.invalid');
      await page.locator('#login-password').fill('fixture');
      await page.locator('#login-login_button').click();
      await page.locator('.fm-home').waitFor();
      const control = page.locator('.main-header .fm-language-control');
      const es = page === spanish;
      const headerFits = () => control.evaluate(el => {
        const header = el.closest('.main-header').getBoundingClientRect();
        const elements = [el.closest('.fm-header-brand').querySelector('.fm-header-title'),
          document.querySelector('#notification_bell a'), el.querySelector('button')];
        const rects = elements.filter(node => node && node.getClientRects().length).map(node => node.getBoundingClientRect());
        return rects.every((r, i) => r.width > 0 && r.left >= 0 && r.right <= innerWidth &&
          r.top >= header.top - 1 && r.bottom <= header.bottom + 1 && (!i || rects[i - 1].right <= r.left + 1));
      });
      assert.ok(await headerFits(), 'Title, bell and language button fit the top bar');
      const toggleLanguage = control.getByRole('button');
      await toggleLanguage.focus();
      await toggleLanguage.press('ArrowDown');
      await control.getByRole('group').waitFor();
      await page.keyboard.press('Escape');
      assert.equal(await toggleLanguage.getAttribute('aria-expanded'), 'false');
      await page.getByRole('heading', {name: es ? 'Inicio' : 'Home', exact: true}).waitFor();
      const format = await page.evaluate(() => {
        const value = Date.UTC(2026, 9, 25, 0, 30);
        return ['Europe/Madrid', 'America/Los_Angeles'].map(zone =>
          fmLanguage.argument({type: 'date', value, zone}));
      });
      assert.match(format[0], /25.*02:30|25.*2:30/);
      assert.match(format[1], /24.*17:30/);
      const league = await page.locator('#selected_league').inputValue();
      await chooseLanguage(control, es ? 'en' : 'es-ES');
      assert.equal(await page.locator('#selected_league').inputValue(), league);
      assert.equal(await page.locator('#shiny-tab-login.active').count(), 1);
      await page.locator('#menu a[data-value="plots"]').evaluate(a => a.click());
      const filters = page.locator('#shiny-tab-plots input[type=radio]');
      await filters.last().evaluate(input => input.click());
      const choice = await filters.last().inputValue();
      await chooseLanguage(control, es ? 'es-ES' : 'en');
      assert.equal(await page.locator('#shiny-tab-plots.active').count(), 1);
      assert.equal(await page.locator('#selected_league').inputValue(), league);
      assert.equal(await filters.last().isChecked(), true);
      assert.equal(await filters.last().inputValue(), choice);
      const datePicker = page.locator('#shiny-tab-plots .shiny-date-range-input input').first();
      const date = await datePicker.inputValue();
      await datePicker.evaluate(el => el.dispatchEvent(new FocusEvent('focusin', {bubbles:true})));
      const month = await datePicker.evaluate(el => {
        const picker = jQuery(el).data('datepicker');
        return picker.picker.find('.datepicker-months .month').first().text().toLowerCase();
      });
      assert.equal(month.startsWith(es ? 'ene' : 'jan'), true);
      assert.equal(await datePicker.inputValue(), date);
      await chooseLanguage(control, 'es-ES');
      if (page.viewportSize().width < 768)
        await page.locator('.sidebar-toggle').first().click();
      const awards = page.locator('#menu a[data-value="round_mvps"]');
      const label = awards.getByText('Premios de la jornada', {exact:true});
      await label.waitFor();
      await page.waitForFunction(() => document.querySelector('.main-sidebar').getBoundingClientRect().left >= -1);
      const fits = () => label.evaluate(el => {
        const link = el.closest('a').getBoundingClientRect();
        const sidebar = el.closest('.main-sidebar').getBoundingClientRect();
        const range = document.createRange();
        range.selectNodeContents(el);
        return Array.from(range.getClientRects()).every(r =>
          r.left >= Math.max(link.left, sidebar.left) - 1 && r.right <= Math.min(link.right, sidebar.right) + 1 &&
          r.top >= link.top - 1 && r.bottom <= link.bottom + 1 && r.width > 0);
      });
      assert.ok(await fits(), 'Every word of the Spanish awards label fits inside its link and sidebar');
      await awards.click();
      await page.locator('#shiny-tab-round_mvps.active')
        .getByRole('heading', {level: 2, name: 'Premios en jornada', exact: true}).waitFor();
      if (page.viewportSize().width < 768 && !await page.locator('body.sidebar-open').count())
        await page.locator('.sidebar-toggle').first().click();
      assert.ok(await fits(), 'The active awards label fits at its heavier font weight');
      if (page.viewportSize().width < 768) {
        await page.locator('#menu a[data-value="rivals"]').click();
        await page.locator('#shiny-tab-rivals.active').waitFor();
        const toggle = page.locator('.sidebar-toggle').first();
        if (await page.locator('body.sidebar-open').count()) await toggle.click();
        const phone = page.viewportSize();
        // AdminLTE keeps the desktop collapse flag when the viewport narrows.
        await page.setViewportSize({width: 1024, height: phone.height});
        if (!await page.locator('body.sidebar-collapse').count()) await toggle.click();
        await chooseLanguage(control, 'es-ES');
        assert.ok(await headerFits(), 'The compact desktop header fits both controls');
        await page.setViewportSize(phone);
        await page.waitForFunction(() => document.querySelector('.main-sidebar').getBoundingClientRect().right <= 0);
        const leaks = await label.evaluate(el => {
          if (getComputedStyle(el).visibility === 'hidden') return false;
          const range = document.createRange();
          range.selectNodeContents(el);
          return Array.from(range.getClientRects()).some(r => r.right > 0 && r.left < innerWidth);
        });
        assert.equal(leaks, false, 'The closed menu must not paint “jornada” over Rivals');
        await toggle.click();
        await page.waitForFunction(() => document.querySelector('.main-sidebar').getBoundingClientRect().left >= -1);
        await label.waitFor();
        assert.ok(await fits(), 'Reopening the phone menu shows the complete awards label');
      }
      assert.equal(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 2), true);
    }
    for (const page of pages) {
      await page.goto('http://127.0.0.1:3895/');
      await page.getByText('Open market player', {exact: true}).click();
      const modal = page.locator('#shiny-modal');
      await modal.locator('[id$="btn_bid_market"]').click();
      const amount = modal.locator('input[type=number]').first();
      await amount.fill('98765');
      const control = modal.locator('.fm-language-control');
      // Flush the amount edit before measuring the language switch.
      await amount.blur();
      await page.waitForTimeout(400);
      let probe = 0;
      const counters = async () => {
        await page.evaluate(() => document.getElementById('audit').click());
        await page.waitForFunction(n => document.getElementById('counters').textContent.startsWith(n + '/'), ++probe);
        return (await page.locator('#counters').textContent()).split('/').slice(1).join('/');
      };
      await control.locator('.fm-language').press('ArrowDown');
      await control.getByRole('group').waitFor();
      await page.keyboard.press('Escape');
      assert.ok(await modal.isVisible(), 'Escape dismisses only the language choices');
      const before = await counters();
      assert.match(before, /^\d+\/0$/);
      await chooseLanguage(control, 'en');
      await chooseLanguage(control, 'es-ES');
      await modal.getByRole('button', {name: 'Enviar puja', exact: true}).waitFor();
      assert.equal(await amount.inputValue(), '98765');
      assert.equal(await modal.locator('.fm-offer-total').textContent(), '98.765 €');
      assert.equal(await counters(), before, 'source reads and transaction submissions must both stay flat');
      assert.equal(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 2), true);
    }
    // Deliberately submit only the documented synthetic rejection, after both
    // isolated zero-write checks. The fixture blocks every real destination.
    const modal = spanish.locator('#shiny-modal');
    await modal.locator('input[type=number]').first().fill('999');
    await modal.getByRole('button', {name: 'Enviar puja', exact: true}).click();
    await spanish.getByText('Has alcanzado el límite de jugadores de la liga.', {exact: false}).waitFor();
    await spanish.getByText('Open rival player', {exact: true}).click();
    await modal.locator('[id$="btn_pay_clause"]').click();
    await modal.getByText('¿Quieres pagar la cláusula de rescisión de este jugador?', {exact: true}).waitFor();
    await modal.getByRole('button', {name: 'Confirmar el pago de la cláusula', exact: true}).waitFor();
    const samples = await spanish.evaluate(() => Array.from({length: 10}, (_, i) => {
      const start = performance.now();
      fmLanguage.switchTo(i % 2 ? 'es-ES' : 'en');
      return performance.now() - start;
    }));
    console.log('Purchase fixture locale switch, maximum of 10 (ms):', Math.max(...samples).toFixed(1));
    assert.deepEqual(errors, []);
    console.log('PASS independent desktop/mobile login, home and open purchase drafts with unchanged request counts');
  } finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
