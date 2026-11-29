// Drive the same toggle and choices that the user sees.
const assert = require('node:assert/strict');
async function chooseLanguage(control, value) {
  const button = control.locator('.fm-language');
  await button.click();
  const options = control.getByRole('group').getByRole('button');
  assert.deepEqual(await options.allTextContents(), ['English', 'Español (España)']);
  await control.locator('[data-fm-language="' + value + '"]').click();
  assert.equal((await button.innerText()).trim(), value === 'es-ES' ? 'ES' : 'EN');
  assert.equal(await button.getAttribute('aria-expanded'), 'false');
  assert.equal(await control.locator('[aria-pressed="true"]').getAttribute('data-fm-language'), value);
}
module.exports = {chooseLanguage};
