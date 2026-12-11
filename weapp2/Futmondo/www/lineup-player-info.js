(function () {
  'use strict';
  const selector = '.fm-lineup-player-info';
  let active, tooltip, pinned;

  function close() {
    if (!active) return;
    active.removeAttribute('aria-describedby');
    tooltip.remove();
    active = tooltip = pinned = null;
    document.removeEventListener('scroll', close, true);
    window.removeEventListener('resize', close);
  }

  function show(button) {
    if (active === button) return;
    close();
    active = button;
    tooltip = document.createElement('div');
    tooltip.id = 'fm-lineup-player-tooltip';
    tooltip.className = 'fm-lineup-player-tooltip';
    tooltip.setAttribute('role', 'tooltip');
    tooltip.textContent = button.getAttribute('aria-label');
    document.body.append(tooltip);
    button.setAttribute('aria-describedby', tooltip.id);
    const anchor = button.getBoundingClientRect();
    const {width, height} = tooltip.getBoundingClientRect();
    const inset = 8;
    const centered = anchor.left + (anchor.width - width) / 2;
    tooltip.style.left = Math.max(inset, Math.min(centered, document.documentElement.clientWidth - width - inset)) + 'px';
    tooltip.style.top = (anchor.top > height + inset ? anchor.top - height - 4 : anchor.bottom + 4) + 'px';
    document.addEventListener('scroll', close, {capture: true, passive: true});
    window.addEventListener('resize', close);
  }

  document.addEventListener('pointerover', event => {
    const button = event.target.closest(selector);
    if (button && event.pointerType === 'mouse' && !pinned) show(button);
  });
  document.addEventListener('pointerout', event => {
    if (!pinned && active && event.pointerType === 'mouse' &&
        active.contains(event.target) && !active.contains(event.relatedTarget)) close();
  });
  document.addEventListener('focusin', event => {
    const button = event.target.closest(selector);
    if (button) show(button);
    else close();
  });
  document.addEventListener('focusout', event => {
    if (!pinned && active === event.target) close();
  });
  document.addEventListener('click', event => {
    const button = event.target.closest(selector);
    if (!button) return;
    if (active === button && pinned) close();
    else {
      show(button);
      pinned = true;
    }
  });
  document.addEventListener('pointerdown', event => {
    if (active && !active.contains(event.target)) close();
  });
  document.addEventListener('keydown', event => {
    if (event.key === 'Escape') close();
  });
  document.addEventListener('fm:language', close);
  $(document).on('shiny:value shiny:unbound', event => {
    if (active && event.target.contains(active)) close();
  });
})();
