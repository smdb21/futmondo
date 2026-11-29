// Native disclosures work with touch and keyboard. Build only the opened player's list.
document.addEventListener('toggle', function (event) {
  const details = event.target;
  if (!details.matches('details.fm-match-player') || !details.open || details.children.length > 1) return;
  const stats = Object.entries(JSON.parse(details.dataset.statistics) || {});
  if (!stats.length) {
    const note = document.createElement('p');
    if (window.fmLanguage) fmLanguage.bind(note, 'lineup.stats_missing');
    else note.textContent = 'No individual statistics published for this match yet.';
    details.appendChild(note);
    return;
  }
  const list = document.createElement('dl');
  list.className = 'fm-match-stats';
  for (const [label, value] of stats) {
    const term = document.createElement('dt');
    if (window.fmLanguage) fmLanguage.setKnown(term, label); else term.textContent = label;
    const count = document.createElement('dd');
    if (typeof value === 'boolean' && window.fmLanguage) fmLanguage.bind(count, value ? 'format.yes' : 'format.no');
    else if (typeof value === 'number' && window.fmLanguage) fmLanguage.bind(count, 'number.value', {value: {type: 'number', value}});
    else count.textContent = typeof value === 'boolean' ? (value ? 'Yes' : 'No') : String(value);
    list.append(term, count);
  }
  details.appendChild(list);
}, true);
