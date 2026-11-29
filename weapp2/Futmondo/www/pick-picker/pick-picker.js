// City centres in longitude/latitude. Clubs in the same urban area share one marker.
const fmPickCities = [
  ['Madrid', -3.704, 40.417, 'real-madrid atletico-de-madrid rayo-vallecano getafe leganes'],
  ['Barcelona', 2.173, 41.387, 'barcelona espanyol'],
  ['Sevilla', -5.984, 37.389, 'sevilla betis'],
  ['València', -.376, 39.470, 'valencia levante'],
  ['Vigo', -8.720, 42.240, 'celta-de-vigo'],
  ['A Coruña', -8.412, 43.362, 'deportivo-de-la-coruna'],
  ['Bilbao', -2.935, 43.263, 'athletic-de-bilbao'],
  ['Donostia / San Sebastián', -1.982, 43.318, 'real-sociedad'],
  ['Vitoria-Gasteiz', -2.673, 42.847, 'deportivo-alaves'],
  ['Santander', -3.810, 43.462, 'racing-santander'],
  ['Pamplona', -1.645, 42.813, 'osasuna'],
  ['Elche', -.698, 38.267, 'elche'],
  ['Vila-real', -.101, 39.939, 'villarreal'],
  ['Málaga', -4.421, 36.720, 'malaga'],
  ['Palma', 2.650, 39.570, 'mallorca'],
  ['Girona', 2.821, 41.979, 'girona'],
  ['Valladolid', -4.724, 41.652, 'real-valladolid'],
  ['Las Palmas de Gran Canaria', -15.436, 28.124, 'las-palmas'],
  ['Oviedo', -5.845, 43.362, 'real-oviedo']
];

function fmPickRender() {
  function player(option, escape, selected) {
    const [clubId, role] = this.settings.pickPlayers[option.value];
    const club = this.settings.pickClubs[clubId];
    const key = 'picks.role_' + role.toLowerCase();
    let status = '';
    if (selected && this.settings.pickSaved) {
      const saved = this.settings.pickSaved.includes(option.value);
      const key = saved ? 'picks.player_saved' : 'picks.player_unsaved';
      status = '<span role="img" data-fm-aria-label="' + key + '" data-fm-title="' + key +
        '" aria-label="' + fmLanguage.message(key) + '" title="' + fmLanguage.message(key) +
        '">' + (saved ? '✓' : '•') + '</span>';
    }
    return '<div><span class="fm-pick-player"><img alt="' + escape(club.name) +
      '" width="20" height="20" src="' + escape(club.crest) + '"><span>' +
      escape(option.label) + '</span><small data-fm-msg="' + key + '">' +
      escape(fmLanguage.message(key)) + '</small>' + status + '</span></div>';
  }
  return {option: player, item(option, escape) { return player.call(this, option, escape, true); }};
}

function fmPickSearch(picker) {
  for (const option of Object.values(picker.options)) {
    const [club, role] = picker.settings.pickPlayers[option.value];
    option.clubName = picker.settings.pickClubs[club].name;
    option.position = role;
  }
  picker.settings.searchField = ['label', 'clubName', 'position'];
}

const fmPickDrafts = new WeakMap();
function fmPickMap(picker) {
  fmPickSearch(picker);
  const layout = picker.$input[0].closest('.fm-pick-layout');
  const game = layout.closest('[data-fm-game]');
  const map = layout.querySelector('.fm-pick-map');
  const tray = layout.querySelector('.fm-pick-cluster');
  const clubs = picker.settings.pickClubs;
  const players = picker.settings.pickPlayers;
  const club = layout.querySelector('.fm-pick-club');
  const role = layout.querySelector('.fm-pick-role');
  const empty = layout.querySelector('.fm-pick-empty');
  const draft = fmPickDrafts.get(game);
  if (draft?.key === picker.settings.draftKey) picker.setValue(draft.ids, true);
  picker.on('change', () => fmPickDrafts.set(game, {key: picker.settings.draftKey, ids: picker.items.slice()}));
  function labelRemove(id, element) {
    const remove = element[0].querySelector('.remove');
    if (!remove) return;
    const args = {player: picker.options[id].label};
    remove.dataset.fmTitle = remove.dataset.fmAriaLabel = 'picks.remove_player';
    remove.dataset.fmArgs = JSON.stringify(args);
    remove.title = fmLanguage.message('picks.remove_player', args);
    remove.setAttribute('aria-label', remove.title);
  }
  picker.items.forEach(id => labelRemove(id, picker.getItem(id)));
  picker.on('item_add', labelRemove);
  function placeholder() {
    picker.settings.placeholder = fmLanguage.message('picks.find_player');
    picker.updatePlaceholder();
  }
  placeholder();
  document.addEventListener('fm:language', placeholder);
  const sorted = Object.keys(clubs).sort((a, b) => clubs[a].name.localeCompare(clubs[b].name));
  sorted.forEach(id => club.add(new Option(clubs[id].name, id)));
  const locations = fmPickCities.map(([city, lon, lat, keys]) => {
    const slugs = keys.split(' ');
    const ids = sorted.filter(id => slugs.includes(clubs[id].key));
    const x = lat < 30 ? (lon + 18.6) * 17 + 6 : (lon + 10.4) * 34;
    const y = lat < 30 ? (29.6 - lat) * 21 + 350 : (44.6 - lat) * 45;
    return {city, ids, x, y};
  }).filter(place => place.ids.length);
  if (!locations.length) map.closest('details').hidden = true;

  const search = picker.search;
  function matches(id) {
    const [team, position] = players[id];
    return (!club.value || club.value === team) && (!role.value || role.value === position);
  }
  picker.search = function(query) {
    const result = search.call(this, query);
    if (!club.value && !role.value) return result;
    const items = result.items.filter(item => matches(item.id));
    return {...result, items, total: items.length};
  };

  function highlight() {
    layout.querySelectorAll('[data-clubs]').forEach(button => {
      const selected = button.dataset.clubs.split(' ').includes(club.value);
      button.classList.toggle('is-selected', selected);
      if (!button.hasAttribute('aria-expanded')) button.setAttribute('aria-pressed', String(selected));
    });
  }
  function filter() {
    picker.refreshOptions(false);
    empty.hidden = Object.keys(players).some(matches);
    highlight();
  }
  function closeTray() {
    tray.hidden = true;
    tray.replaceChildren();
    map.querySelector('[aria-expanded="true"]')?.setAttribute('aria-expanded', 'false');
  }
  club.addEventListener('change', () => { closeTray(); filter(); });
  role.addEventListener('change', filter);

  function clubButton(id, showName) {
    const data = clubs[id];
    const button = document.createElement('button');
    button.type = 'button';
    button.title = data.name;
    button.setAttribute('aria-label', data.name);
    button.dataset.clubs = id;
    const image = document.createElement('img');
    image.src = data.crest;
    image.alt = '';
    image.width = 22;
    image.height = 22;
    image.addEventListener('error', () => image.replaceWith(document.createTextNode(data.name.slice(0, 2))), {once:true});
    button.append(image);
    if (showName) button.append(document.createTextNode(data.name));
    button.addEventListener('click', () => {
      club.value = club.value === id ? '' : id;
      if (showName) map.querySelector('[aria-expanded="true"]')?.focus();
      closeTray();
      filter();
      if (!empty.hidden || picker.isFull()) return;
      picker.focus();
      picker.open();
    });
    return button;
  }

  // Keep neighbouring cities separate, moving only pins that would collide.
  let previousWidth = 0;
  function draw() {
    const width = map.clientWidth;
    if (!width || width === previousWidth) return;
    previousWidth = width;
    closeTray();
    map.replaceChildren();
    const placed = [];
    const scale = width / 540;
    locations.forEach(place => {
      const {city, ids} = place;
      const originX = place.x * scale;
      const originY = place.y * scale;
      let x = originX, y = originY;
      const fits = () => x >= 16 && y >= 16 && x <= width - 16 && y <= 410 * scale - 16 &&
        placed.every(pin => Math.hypot(pin.x - x, pin.y - y) >= 33);
      for (let radius = 8; !fits() && radius <= 96; radius += 8) {
        for (let angle = 0; angle < 16; angle++) {
          x = originX + radius * Math.cos(angle * Math.PI / 8);
          y = originY + radius * Math.sin(angle * Math.PI / 8);
          if (fits()) break;
        }
      }
      placed.push({x, y});
      const distance = Math.hypot(x - originX, y - originY);
      if (distance > 1) {
        const leader = document.createElement('i');
        leader.className = 'fm-pick-leader';
        Object.assign(leader.style, {left: originX + 'px', top: originY + 'px', width: distance + 'px',
          transform: 'rotate(' + Math.atan2(y - originY, x - originX) + 'rad)'});
        map.append(leader);
      }
      let button;
      if (ids.length === 1) button = clubButton(ids[0], false);
      else {
        button = document.createElement('button');
        button.type = 'button';
        button.textContent = ids.length;
        button.dataset.clubs = ids.join(' ');
        button.dataset.fmAriaLabel = 'picks.city_clubs';
        button.dataset.fmArgs = JSON.stringify({city: city, count: ids.length});
        button.setAttribute('aria-label', fmLanguage.message('picks.city_clubs', JSON.parse(button.dataset.fmArgs)));
        button.title = city;
        button.setAttribute('aria-expanded', 'false');
        button.setAttribute('aria-controls', tray.id);
        button.addEventListener('click', () => {
          const wasOpen = button.getAttribute('aria-expanded') === 'true';
          closeTray();
          if (wasOpen) return;
          button.setAttribute('aria-expanded', 'true');
          tray.setAttribute('aria-label', city);
          tray.replaceChildren(...ids.map(id => clubButton(id, true)));
          tray.hidden = false;
          highlight();
          tray.firstElementChild.focus();
        });
      }
      button.className = 'fm-pick-pin';
      button.style.left = x + 'px';
      button.style.top = y + 'px';
      map.append(button);
    });
    highlight();
  }
  tray.id = picker.$input[0].id + '-map-clubs';
  tray.addEventListener('keydown', event => {
    if (event.key === 'Escape') {
      map.querySelector('[aria-expanded="true"]')?.focus();
      closeTray();
    }
  });
  draw();
  const observer = new ResizeObserver(draw);
  observer.observe(map);
  function dispose() {
    observer.disconnect();
    document.removeEventListener('fm:language', placeholder);
  }
  picker.$input.one('shiny:unbound', dispose);
  picker.on('destroy', dispose);
}
