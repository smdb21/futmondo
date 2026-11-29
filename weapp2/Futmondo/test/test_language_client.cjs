const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const catalog = require('../www/messages.json');
const words = new Set(Object.values(catalog).map(entry => entry.en));
const files = fs.readdirSync('www').filter(name => name.endsWith('.js'));
for (const name of files) {
  const code = fs.readFileSync(path.join('www', name), 'utf8');
  for (const match of code.matchAll(/(?:fmLanguage|language)\.bind\([^,\n]+,\s*['"]([\w.]+)['"]/g))
    assert.ok(catalog[match[1]], name + ' references missing key ' + match[1]);
  for (const match of code.matchAll(/(?:\.textContent\s*=\s*|\.setAttribute\(\s*['"](?:aria-label|placeholder|title)['"]\s*,\s*)(['"])([^'"\n]+)\1\s*[;)]/g)) {
    const value = match[2].trim();
    if (!/[A-Za-z]{2}/.test(value)) continue;
    assert.ok(words.has(value), name + ' adds uncatalogued display text: ' + value);
  }
}
console.log('PASS browser display literals and static message keys in ' + files.length + ' scripts');

const vm = require('node:vm');
let tooltips;
const window = {Plotly: {restyle(plot, update) {tooltips = update.hovertemplate;}, relayout() {}}};
const document = {documentElement: {}, readyState: 'loading', addEventListener() {}, dispatchEvent() {},
  querySelectorAll() {return [];}, getElementById() {return {textContent: JSON.stringify(catalog)};}};
vm.runInNewContext(fs.readFileSync('www/language.js', 'utf8'), {window, document, Intl, Event});
window.fmLanguage.switchTo('es-ES');
const player = 'Álex {round} <B>';
const stamp = Date.UTC(2026, 9, 25, 0, 30);
const traces = [
  {x: [4], y: [-2], customdata: [4], meta: {fm_hover: 'card_points', dates: [stamp],
    calendar: [true], zone: 'Europe/Madrid', status: ['final']}},
  {name: player, x: ['2026-10-24'], y: [15000], meta: {fm_hover: 'history'}},
  {x: [-12345], y: [player], meta: {fm_hover: 'rival_cash'}}
];
window.fmLanguage.plotLabels({layout: {}, data: traces});
assert.match(tooltips[0][0], /Jornada 4.*Puntos: -2.*Fecha de la jornada: .*2:30.*Definitiva/);
assert.match(tooltips[1][0], /Álex \{round\} &lt;B&gt;.*15\.000\s€/);
assert.match(tooltips[2][0], /Saldo estimado.*-12\.345\s€/);
console.log('PASS Spanish historic chart hovers preserve names, signed values and time zones');
