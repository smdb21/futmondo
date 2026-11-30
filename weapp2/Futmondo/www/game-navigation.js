(function () {
  const phone = window.matchMedia('(max-width: 767px)');

  $(document).on('shiny:value', function (event) {
    if (!event.name.endsWith('section') || typeof event.value !== 'string') return;
    const page = document.querySelector('[data-fm-section-output="' + CSS.escape(event.name) + '"]');
    if (!page) return;

    const previous = page.dataset.fmSection || 'menu';
    const section = event.value;
    page.dataset.fmSection = section;

    // Conditional panels and permission-dependent tiles finish updating after this event.
    requestAnimationFrame(function () {
      if (page.dataset.fmSection !== section) return;
      const menu = page.querySelector('.fm-game-menu');
      menu.querySelectorAll('button[data-section]').forEach(function (tile) {
        if (tile.dataset.section === section) tile.setAttribute('aria-current', 'true');
        else tile.removeAttribute('aria-current');
      });
      if (!phone.matches || section === previous || !page.getClientRects().length) return;

      if (section === 'menu') {
        const tile = menu.querySelector('[data-section="' + CSS.escape(previous) + '"]');
        const control = tile && (tile.querySelector('input') || tile);
        const target = control && !control.disabled && control.getClientRects().length
          ? control : menu.querySelector('button:not(:disabled), input:checked');
        if (target) target.focus();
      } else {
        const back = page.querySelector('.fm-game-back');
        if (back) {
          back.focus({preventScroll: true});
          back.scrollIntoView({block: 'nearest'});
        }
      }
    });
  });
})();
