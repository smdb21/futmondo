// Shiny sends the championship players once as native options grouped by club ID.
function fmPickExclusions(picker) {
  fmPickSearch(picker);
  const clubs = document.getElementById(picker.settings.clubsInput);
  const scope = document.getElementById(picker.settings.scopeInput);
  const role = document.getElementById(picker.settings.roleInput);
  const byClub = new Map();
  for (const option of Object.values(picker.options)) {
    const club = option[picker.settings.optgroupField];
    if (!byClub.has(club)) byClub.set(club, []);
    const player = {...option};
    delete player[picker.settings.optgroupField];
    byClub.get(club).push(player);
  }

  function filterPlayers() {
    const before = picker.items.slice();
    const single = scope.querySelector('input:checked')?.value === 'single';
    const options = ($(clubs).val() || []).flatMap(club => byClub.get(club) || [])
      .filter(option => !single || option.position === role.value);
    picker.clear(true);
    picker.clearOptions(true);
    picker.addOption(options);
    const kept = before.filter(id => Object.hasOwn(picker.options, id));
    picker.setValue(kept, true);
    picker.refreshOptions(false);
    if (kept.length !== before.length) picker.$input.trigger('change');
  }

  $([clubs, scope, role]).off('change.pickExclusions').on('change.pickExclusions', filterPlayers);
  filterPlayers();
}
