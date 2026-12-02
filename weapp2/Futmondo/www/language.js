(function () {
  'use strict';
  const catalog = JSON.parse(document.getElementById('fm-messages').textContent);
  const byEnglish = new Map(Object.entries(catalog).map(([key, entry]) => [entry.en, key]));
  const locales = {en: 'en-GB', 'es-ES': 'es-ES'};
  let language = 'en';
  try { if (localStorage.getItem('fm-language') === 'es-ES') language = 'es-ES'; } catch (_) {}
  const formatters = new Map();
  function formatter(type, zone) {
    const key = [language, type, zone].join('/');
    if (!formatters.has(key)) {
      const locale = locales[language];
      const format = type === 'date' ? new Intl.DateTimeFormat(locale, {
        dateStyle: 'short', timeStyle: 'short', timeZone: zone
      }) : new Intl.NumberFormat(locale, type === 'money' ? {
        style: 'currency', currency: 'EUR', minimumFractionDigits: 0, maximumFractionDigits: 2
      } : {maximumFractionDigits: 3});
      if (formatters.size >= 32) formatters.clear();
      formatters.set(key, format);
    }
    return formatters.get(key);
  }
  function argument(arg) {
    if (arg == null) return catalog['ui.unavailable'][language];
    if (typeof arg !== 'object') return String(arg);
    if (arg.type === 'message') return message(arg.key, arg.args);
    if (!Number.isFinite(arg.value)) return catalog[arg.type === 'date' ? 'date.unknown' : 'ui.unavailable'][language];
    return formatter(arg.type, arg.zone).format(arg.value);
  }
  function message(key, args = {}) {
    const entry = catalog[key];
    if (!entry) throw Error('Unknown message key: ' + key);
    return entry[language].replace(/\{(\w+)\}/g, (_, field) => {
      if (!Object.prototype.hasOwnProperty.call(args, field)) throw Error('Missing argument for ' + key);
      return argument(args[field]);
    });
  }
  function render(el) {
    const args = el.dataset.fmArgs ? JSON.parse(el.dataset.fmArgs) : {};
    const value = message(el.dataset.fmMsg, args);
    if (el.textContent !== value) el.textContent = value;
  }
  function bind(el, key, args = {}) {
    el.dataset.fmMsg = key;
    if (Object.keys(args).length) el.dataset.fmArgs = JSON.stringify(args);
    else delete el.dataset.fmArgs;
    render(el);
  }
  function setKnown(el, text) {
    const key = byEnglish.get(text);
    if (key) bind(el, key);
    else { delete el.dataset.fmMsg; delete el.dataset.fmArgs; el.textContent = text; }
  }
  // Only marked copy and widget chrome participate. Never walk data cells,
  // selected options, user-entered values or names looking for English words.
  const attributes = ['title', 'aria-label', 'placeholder'];
  function translateAttributes(el) {
    for (const attr of attributes) {
      const key = el.getAttribute('data-fm-' + attr);
      if (key) {
        const value = message(key, el.dataset.fmArgs ? JSON.parse(el.dataset.fmArgs) : {});
        if (el.getAttribute(attr) !== value) el.setAttribute(attr, value);
      }
    }
  }
  // Widget data and controls share a DOM. Only the widget's own chrome and
  // select options explicitly marked by the static UI may change language.
  const columnControls = '.fm-player-table .rt-th[aria-sort],.fm-league-transfers .rt-th[aria-sort],.fm-player-table .rt-filter';
  const chrome = columnControls + ',.rt-page-button,.rt-page-info,.rt-page-size,.rt-no-data,.rt-search,.rt-page-size-select,.rt-page-jump,.shiny-output-error';
  const widgetLabels = new WeakMap();
  function widgetText(el, attr, translate) {
    const current = attr ? el.getAttribute(attr) : el.textContent;
    if (!current || (!attr && el.childElementCount)) return;
    const saved = widgetLabels.get(el) || {};
    const prior = saved[attr];
    const original = prior?.display === current ? prior.original : current;
    const display = translate(original);
    if (display == null) return;
    saved[attr] = {original, display};
    widgetLabels.set(el, saved);
    if (display !== current) {
      if (attr) el.setAttribute(attr, display);
      else if (el.childNodes.length === 1 && el.firstChild.nodeType === Node.TEXT_NODE) el.firstChild.data = display;
      else el.textContent = display;
    }
  }
  const pageInfoObservers = new WeakSet();
  function widget(el) {
    if (el.matches('.rt-filter, .rt-search') && el.closest('.fm-player-table')) {
      // These text fields filter data. Password managers can mistake the
      // owner column for a login field, including when it is offscreen.
      if (!el.hasAttribute('autocomplete')) el.setAttribute('autocomplete', 'off');
      if (!el.hasAttribute('data-lpignore')) el.setAttribute('data-lpignore', 'true');
    }
    if (el.matches('.rt-page-size')) {
      const select = el.querySelector('.rt-page-size-select');
      const before = select?.previousSibling;
      if (!before || before.nodeType !== Node.TEXT_NODE) return;
      const [prefix, suffix] = catalog['table.show_rows'][language].split('{rows}');
      if (before.data !== prefix) before.data = prefix;
      let after = select.nextSibling;
      if (!after && suffix) {
        after = document.createTextNode(suffix);
        el.append(after);
      } else if (after?.nodeType === Node.TEXT_NODE && after.data !== suffix) after.data = suffix;
      return;
    }
    if (el.matches('.rt-page-info') && !pageInfoObservers.has(el)) {
      pageInfoObservers.add(el);
      // React updates the existing text node when the page or page size changes.
      new MutationObserver(() => widget(el)).observe(el, {subtree: true, characterData: true});
    }
    if (el.matches(columnControls)) {
      // Use the same marked header for its sort button and column filter.
      let header = el;
      const filter = el.classList.contains('rt-filter');
      if (filter) {
        const cell = el.closest('.rt-td-filter');
        if (!cell) return;
        const index = Array.prototype.indexOf.call(cell.parentNode.children, cell);
        header = cell.closest('.rt-table')?.querySelector('.rt-tr-header')?.children[index];
      }
      const label = header?.querySelector('[data-fm-msg]');
      if (label) widgetText(el, 'aria-label', original => language === 'en' ? original :
        message(filter ? 'table.filter_column' : 'table.sort_column', {column:
          message(label.dataset.fmMsg, label.dataset.fmArgs ? JSON.parse(label.dataset.fmArgs) : {})}));
      return;
    }
    const translate = text => {
      const key = byEnglish.get(text);
      if (key) return message(key);
      const rows = /^(\d+)–(\d+) of (\d+) rows$/.exec(text);
      if (rows && rows[3] === '0') return message('table.page_info_empty');
      if (rows && rows[3] === '1') return message('table.page_info_one');
      if (rows) return message('table.page_info', {first: rows[1], last: rows[2], total: rows[3]});
      const page = /^Page (\d+)$/.exec(text);
      if (page) return message('table.number', {page: page[1]});
    };
    widgetText(el, '', translate);
    for (const attr of attributes) widgetText(el, attr, translate);
  }
  // bootstrap-datepicker keeps the input value and the displayed month apart.
  // Repaint its labels without calling update(), setDate() or triggering change.
  function calendar(input) {
    const $ = window.jQuery;
    const picker = $ && $(input).data('datepicker');
    if (!picker || !$.fn.bsDatepicker || picker.o.language === language) return;
    const translations = $.fn.bsDatepicker.dates;
    if (language === 'es-ES' && !translations[language]) {
      const names = (unit, width, count) => {
        const fmt = new Intl.DateTimeFormat(language, {[unit]: width, timeZone: 'UTC'});
        return Array.from({length: count}, (_, i) => fmt.format(unit === 'weekday'
          ? Date.UTC(2023, 0, 1 + i) : Date.UTC(2023, i, 1)));
      };
      const weekdays = names('weekday', 'long', 7);
      translations[language] = {days: weekdays, daysShort: names('weekday', 'short', 7),
        daysMin: weekdays.map(day => day.slice(0, 2)), months: names('month', 'long', 12),
        monthsShort: names('month', 'short', 12), today: message('calendar.today'), clear: message('ui.clear')};
    }
    picker.o.language = language;
    picker.picker.find('.datepicker-days thead tr').has('.dow').remove();
    picker.fillDow();
    picker.fillMonths();
    picker.fill();
  }
  const choiceMaps = new WeakMap();
  function authoredChoices(select) {
    let choices = choiceMaps.get(select);
    if (!choices) {
      choices = new Map(Object.entries(JSON.parse(select.dataset.fmChoices)));
      choiceMaps.set(select, choices);
    }
    return choices;
  }
  function choiceScore(control, query) {
    const score = control.getScoreFunction(query);
    const select = control.$input[0];
    if (!select.dataset.fmChoices) return score;
    const scores = new Map();
    for (const [value, key] of authoredChoices(select)) {
      const label = catalog[key]['es-ES'];
      scores.set(value, score({[control.settings.labelField]: label}));
    }
    return option => Math.max(score(option), scores.get(option[control.settings.valueField]) || 0);
  }
  function selectItem(el) {
    const select = el.closest('.form-group')?.querySelector('select');
    if (!select) return;
    if (select.closest('[data-fm-event-options]') && el.dataset.value !== 'All') {
      const code = el.dataset.value;
      const key = 'event.' + code;
      const label = catalog[key] ? message(key) : message('event.other', {code});
      if (!el.childElementCount && el.textContent !== label) el.textContent = label;
      return;
    }
    if (!select.dataset.fmChoices) return;
    const key = authoredChoices(select).get(el.dataset.value);
    if (key && !el.childElementCount) {
      const label = message(key);
      if (el.textContent !== label) el.textContent = label;
    }
  }

  // Batch all Plotly axis changes into one local relayout per plot. The
  // original titles live with the widget and survive language switches.
  const hoverLanguages = new WeakMap();
  function plotHover(plot) {
    const updates = [], indexes = [];
    const escape = value => String(value ?? '').replaceAll('&', '&amp;').replaceAll('<', '&lt;').replaceAll('>', '&gt;');
    let dates;
    const civilDate = value => (dates ||= new Intl.DateTimeFormat(locales[language], {dateStyle: 'medium', timeZone: 'UTC'})).format(new Date(String(value).slice(0, 10) + 'T12:00:00Z'));
    for (const [index, trace] of (plot.data || []).entries()) {
      const kind = trace.meta?.fm_hover;
      if (!kind || hoverLanguages.get(trace) === language || !trace.y?.length) continue;
      const labels = Array.from(trace.y, (value, i) => {
        const money = argument({type: 'money', value});
        const number = argument({type: 'number', value});
        const x = trace.x[i];
        let lines;
        if (kind === 'card_value') {
          lines = [argument({type: 'date', value: trace.customdata[i], zone: trace.meta.zone}),
            message('card.value_detail', {amount: money})];
        } else if (kind === 'card_points') {
          const item = data => Array.isArray(data) ? data[i] : data;
          lines = [message('home.round', {round: trace.customdata[i]}), message('card.score_detail', {points: number})];
          if (Number.isFinite(item(trace.meta.dates))) {
            const date = argument({type: 'date', value: item(trace.meta.dates), zone: trace.meta.zone});
            lines.push(item(trace.meta.calendar) ? message('card.calendar_date', {date}) : date);
          }
          const status = item(trace.meta.status);
          if (status) {
            const key = 'card.score_' + String(status).toLowerCase();
            lines.push(catalog[key] ? message(key) : status);
          }
        } else if (kind === 'rival_value') {
          lines = [trace.name, argument({type: 'date', value: trace.customdata[i], zone: trace.meta.zone}),
            message('plot.rival_valuation', {amount: money})];
        } else if (kind.startsWith('rival_')) {
          const key = {rival_liquid: 'plot.rival_cash', rival_cash: 'plot.rival_estimate',
            rival_investment: 'plot.rival_purchases', rival_volume: 'plot.rival_volume'}[kind];
          lines = [value, message(key || 'plot.rival_volume', {amount: argument({type: 'money', value: x})})];
        } else if (kind === 'history') lines = [trace.name, civilDate(x), money];
        else if (kind === 'transfers') {
          const start = trace.meta.start[i], end = trace.meta.end[i];
          const range = start === end ? civilDate(start) : message('plot.date_range', {start: civilDate(start), end: civilDate(end)});
          const count = trace.customdata[i];
          lines = [range, money, count === 1 ? message('plot.one_transfer') : message('plot.many_transfers', {count})];
        } else if (kind === 'owned') {
          lines = [trace.customdata[i], x === 1 ? message('plot.single_owned') : message('plot.owned_count', {count: x})];
        } else {
          const before = String(x).startsWith('Before ');
          const round = message(before ? 'plot.before_round' : 'home.round', {round: before ? String(x).slice(7) : x});
          lines = [trace.name, round, message(kind === 'rank' ? 'plot.rank_value' : 'plot.points_value', {value: number})];
        }
        return '<b>' + escape(lines[0]) + '</b><br>' + lines.slice(1).map(escape).join('<br>') + '<extra></extra>';
      });
      hoverLanguages.set(trace, language);
      indexes.push(index);
      updates.push(labels);
    }
    if (indexes.length) window.Plotly.restyle(plot, {hovertemplate: updates}, indexes);
  }
  const axes = new WeakMap();
  function plotLabels(plot) {
    if (!window.Plotly || !plot.layout) return;
    plotHover(plot);
    const saved = axes.get(plot) || {};
    const changes = {};
    for (const axis of ['xaxis', 'yaxis', 'xaxis2', 'yaxis2']) {
      const title = plot.layout[axis]?.title;
      const current = typeof title === 'string' ? title : title?.text;
      if (!current) continue;
      const prior = saved[axis];
      const key = prior?.display === current ? prior.key : byEnglish.get(current);
      if (!key) continue;
      const display = message(key);
      saved[axis] = {key, display};
      if (display !== current) changes[axis + '.title.text'] = display;
    }
    axes.set(plot, saved);
    if (Object.keys(changes).length) window.Plotly.relayout(plot, changes);
  }
  const selector = '[data-fm-msg],[data-fm-language],[data-fm-title],[data-fm-aria-label],[data-fm-placeholder],.modal-header,dialog.fm-login-dialog,[data-fm-money],.selectize-control [data-value],' + chrome;
  function visit(el) {
    if (el.hasAttribute('data-fm-money')) {
      const value = argument({type: 'money', value: Number(el.dataset.fmMoney)});
      if (el.textContent !== value) el.textContent = value;
    } else if (el.matches(chrome)) widget(el);
    else if (el.matches('.selectize-control [data-value]')) selectItem(el);
    else if (el.dataset.fmMsg) render(el);
    else if (el.hasAttribute('data-fm-language')) {
      const checked = String(el.dataset.fmLanguage === language);
      if (el.getAttribute('aria-pressed') !== checked) el.setAttribute('aria-pressed', checked);
    }
    else if (el.matches('.modal-header,dialog.fm-login-dialog')) {
      const original = document.querySelector('.fm-header-brand .fm-language-control');
      if (original && !el.querySelector('.fm-language-control')) {
        const control = original.cloneNode(true);
        control.querySelector('.fm-language-options').hidden = true;
        control.querySelector('.fm-language').setAttribute('aria-expanded', 'false');
        el.append(control);
      }
    }
    translateAttributes(el);
  }
  function scan(root) {
    if (root.nodeType === 1 && root.matches(selector)) visit(root);
    root.querySelectorAll(selector).forEach(visit);
  }
  function switchTo(next) {
    if (!Object.hasOwn(locales, next)) return;
    language = next;
    document.documentElement.lang = next;
    try { localStorage.setItem('fm-language', next); } catch (_) {}
    scan(document);
    document.querySelectorAll('.js-plotly-plot').forEach(plotLabels);
    document.dispatchEvent(new Event('fm:language'));
  }
  document.documentElement.lang = language;
  let openControl = null;
  function setOpenControl(control) {
    if (openControl) {
      openControl.querySelector('.fm-language-options').hidden = true;
      openControl.querySelector('.fm-language').setAttribute('aria-expanded', 'false');
    }
    openControl = control;
    if (control) {
      control.querySelector('.fm-language-options').hidden = false;
      control.querySelector('.fm-language').setAttribute('aria-expanded', 'true');
    }
  }
  document.addEventListener('click', event => {
    const clear = event.target.closest('[data-fm-clear-table]');
    const tableId = clear?.dataset.fmClearTable;
    if (tableId && document.getElementById(tableId)?.querySelector('.rt-table')) {
      window.Reactable.setSearch(tableId, undefined);
      window.Reactable.setAllFilters(tableId, []);
    }
    const control = event.target.closest('.fm-language-control');
    const option = event.target.closest('[data-fm-language]');
    if (option) {
      switchTo(option.dataset.fmLanguage);
      setOpenControl(null);
      control.querySelector('.fm-language').focus();
    } else if (event.target.closest('.fm-language')) {
      setOpenControl(openControl === control ? null : control);
    } else if (openControl && !openControl.contains(event.target)) setOpenControl(null);
  });
  document.addEventListener('focusin', event => {
    if (openControl && !openControl.contains(event.target)) setOpenControl(null);
  });
  document.addEventListener('keydown', event => {
    const control = event.target.closest('.fm-language-control');
    if (!control) return;
    if (event.key === 'Escape' && openControl === control) {
      event.preventDefault();
      event.stopPropagation();
      setOpenControl(null);
      control.querySelector('.fm-language').focus();
    } else if (event.key === 'ArrowDown' || event.key === 'ArrowUp') {
      event.preventDefault();
      if (openControl !== control) setOpenControl(control);
      const options = Array.from(control.querySelectorAll('[data-fm-language]'));
      const index = options.indexOf(event.target);
      const next = index < 0 ? (event.key === 'ArrowDown' ? 0 : options.length - 1)
        : (index + (event.key === 'ArrowDown' ? 1 : -1) + options.length) % options.length;
      options[next].focus();
    }
  }, true);
  window.fmLanguage = {choiceScore, plotLabels, message, bind, setKnown, argument, switchTo,
    key: text => byEnglish.get(text), get language() { return language; }};
  function start() {
    const dateInputs = '.shiny-date-input input,.shiny-date-range-input input';
    document.addEventListener('focusin', event => {
      if (event.target.matches(dateInputs)) calendar(event.target);
    });
    document.addEventListener('fm:language', () => document.querySelectorAll(dateInputs).forEach(calendar));
    scan(document);
    new MutationObserver(records => {
      for (const record of records) {
        if (record.target.nodeType === 1 && record.target.matches(chrome)) widget(record.target);
        for (const node of record.addedNodes) if (node.nodeType === 1 && node.isConnected) scan(node);
      }
    }).observe(document.body, {subtree: true, childList: true});
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', start, {once: true});
  else start();
}());
