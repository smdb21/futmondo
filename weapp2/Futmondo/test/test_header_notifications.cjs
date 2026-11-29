// Start Rscript test/test_browser_app.R from the application directory first.
const assert = require('node:assert/strict');
const { chromium } = require(process.env.FUTMONDO_PLAYWRIGHT || (process.env.FUTMONDO_TEST_NODE_MODULES || '/tmp/futmondo-review-tools/node_modules') + '/playwright');
(async () => {
  const browser = await chromium.launch({headless:true,executablePath:process.env.FUTMONDO_TEST_CHROMIUM || undefined,args:['--no-sandbox']});
  try {
    for (const width of [320,390,1440]) {
      const page = await browser.newPage({viewport:{width,height:900}});
      const errors = [];
      page.on('pageerror', error => errors.push(error.message));
      await page.route('**/*', route => {
        const url = route.request().url();
        if (url.startsWith('http://127.0.0.1:38765/')) return route.continue();
        if (url.endsWith('/club-a.png')) return route.fulfill({contentType:'image/png',
          body: Buffer.from('iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+/6xkAAAAASUVORK5CYII=', 'base64')});
        return route.abort();
      });
      await page.goto('http://127.0.0.1:38765/');
      const bell = page.locator('#open_notifications');
      await page.locator('#login-open_login').click();
      assert.equal(await bell.isVisible(),false);
      await page.locator('#login-user_name').fill('offline@example.invalid');
      await page.locator('#login-password').fill('fixture');
      await page.locator('#login-login_button').click();
      await page.waitForFunction(() => document.querySelector('#open_notifications')?.getAttribute('aria-label') === 'Notifications (1 unread)', null, {timeout:15000});
      await bell.waitFor();
      assert.equal(await bell.innerText(), '');
      assert.equal(await bell.locator('.fa-bell').count(), 1);
      const brand = await page.locator('.fm-header-title').boundingBox();
      const mark = await bell.boundingBox();
      assert.ok(brand && mark && mark.x >= brand.x + brand.width, 'Bell follows Futmondo');
      assert.ok(Math.abs((brand.y + brand.height/2) - (mark.y + mark.height/2)) < 2, 'Bell and title share one line');
      assert.ok(mark.x >= 0 && mark.x + mark.width <= width, 'Header bell fits viewport');
      const dot = bell.locator('.fm-notification-unread-dot');
      assert.equal(await dot.count(), 1);
      const dotBounds = await dot.boundingBox();
      assert.ok(dotBounds && dotBounds.width === 7 && dotBounds.height === 7, 'Unread header dot stays compact');
      assert.equal(await bell.getAttribute('title'), 'Notifications (1 unread)');
      const tile = page.locator('.fm-home-tile[data-fm-page="notifications"]');
      const badge = tile.locator('.fm-home-unread-count');
      await badge.waitFor();
      assert.equal((await badge.locator('[aria-hidden="true"]').innerText()).trim(), '1');
      assert.equal((await badge.locator('.sr-only').textContent()).trim(), '1 unread notification');
      assert.equal(await page.getByRole('button', {name:/Notifications\s+1 unread/}).count(), 1);
      assert.equal(await badge.evaluate(el => getComputedStyle(el).backgroundColor),
        await dot.evaluate(el => getComputedStyle(el).backgroundColor));
      const tileBounds = await tile.boundingBox();
      const badgeBounds = await badge.boundingBox();
      assert.ok(badgeBounds.x >= tileBounds.x && badgeBounds.x + badgeBounds.width <= tileBounds.x + tileBounds.width);
      await tile.click();
      await page.locator('#shiny-tab-notifications.active').waitFor();
      assert.equal(await page.locator('#open_notifications').count(), 1);
      const card = page.locator('#notifications-items .fm-notification-unread');
      await card.waitFor();
      const inbox = await page.locator('#notifications-items').boundingBox();
      const bounds = await card.boundingBox();
      assert.equal(await card.evaluate(el => getComputedStyle(el).position), 'static', 'Unread cards remain in normal document flow');
      assert.ok(inbox && bounds && bounds.width >= inbox.width - 2, `${width}px unread card fills the inbox`);
      assert.ok(bounds.x >= 0 && bounds.x + bounds.width <= width, `${width}px unread card fits viewport`);
      assert.ok(await card.locator('strong').innerText(), 'Unread message remains visible');
      assert.match(await card.innerText(), /Player 1/);
      assert.equal(await card.evaluate(el => el.scrollWidth > el.clientWidth + 2), false, `${width}px unread card has no horizontal overflow`);
      for (const label of ['Player details', 'Mark read']) {
        const button = card.getByRole('button', {name:label,exact:true});
        assert.ok(await button.isVisible(), `${width}px ${label} is visible`);
        const action = await button.boundingBox();
        assert.ok(action && action.x >= bounds.x && action.x + action.width <= bounds.x + bounds.width && action.y >= bounds.y && action.y + action.height <= bounds.y + bounds.height, `${width}px ${label} fits inside unread card`);
      }
      assert.equal(await page.evaluate(() => document.documentElement.scrollWidth > innerWidth + 2), false, `${width}px notifications page has no horizontal overflow`);
      const crest = card.locator('img.fm-team-crest');
      await crest.waitFor();
      await page.waitForFunction(() => document.querySelector('#notifications-items .fm-team-crest')?.naturalWidth > 0);
      assert.equal(await crest.getAttribute('alt'), 'Club A');
      assert.match(await crest.getAttribute('src'), /\/club-a\.png$/);
      for (let opening = 0; opening < 2; opening++) {
        await card.getByRole('button', {name:'Player details',exact:true}).click();
        const dialog = page.locator('#shiny-modal');
        const player = dialog.locator('.player-card-identity[data-player-id="p1"]');
        await player.waitFor();
        assert.match(await player.innerText(), /Player 1/);
        await page.waitForFunction(() => {
          const identity = document.querySelector('#shiny-modal .player-card-identity[data-player-id="p1"]');
          const bounds = identity?.getBoundingClientRect();
          return bounds && bounds.height > 0 && bounds.top >= 0 && bounds.top < innerHeight;
        });
        const toolbar = dialog.locator('.player-card-toolbar');
        const heading = dialog.getByRole('heading', {name:'Player details',exact:true});
        assert.equal(await heading.count(), 1);
        const language = toolbar.locator('.fm-language');
        await language.click();
        await toolbar.locator('[data-fm-language="es-ES"]').click();
        const spanishHeading = dialog.getByRole('heading', {name:'Ficha del jugador',exact:true});
        await spanishHeading.waitFor();
        assert.equal(await spanishHeading.count(), 1);
        const close = toolbar.locator('[data-dismiss="modal"]');
        assert.equal(await close.getAttribute('aria-label'), 'Cerrar la ficha del jugador');
        // Shiny emits a bubbling hidden event when a conditional panel disappears.
        await player.evaluate(el => window.jQuery(el).trigger('hidden'));
        const info = toolbar.locator('.fm-info-panel > summary');
        await info.click();
        assert.ok(await toolbar.locator('.fm-info-panel[open] .fm-info-body').first().isVisible());
        await info.click();
        const titleBounds = await spanishHeading.boundingBox();
        const closeBounds = await close.boundingBox();
        assert.ok(closeBounds.x + closeBounds.width <= width && closeBounds.y < titleBounds.y + titleBounds.height,
          'Close control shares the title row and fits the viewport');
        await language.click();
        await toolbar.locator('[data-fm-language="en"]').click();
        await close.click();
        await dialog.waitFor({state:'hidden'});
      }
      if (width > 767) {
        await page.locator('.sidebar-toggle').click();
        await page.waitForFunction(() => document.body.classList.contains('sidebar-collapse'), null, {timeout:15000});
        await bell.click();
        const compact = await bell.boundingBox();
        assert.ok(compact && compact.x >= 0 && compact.x + compact.width <= width, 'Collapsed header bell remains visible');
      }
      assert.deepEqual(errors, []);
      await page.screenshot({path:`/tmp/futmondo-header-notifications-${width}.png`});
      console.log(`PASS ${width}px: header bell/dot, Home unread count and navigation, full-width unread card, visible message/actions and no horizontal overflow`);
      await page.close();
    }
  } finally { await browser.close(); }
})().catch(error => { console.error(error.stack); process.exitCode = 1; });
