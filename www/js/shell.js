// Menus, docks and the print layout. Buttons say what they do with data attributes,
// written by action_attrs() and input_attrs() in R/ui_components.R.
(function () {
  'use strict';

  const NARROW_SCREEN = 900;                  // matches the media query in app.css
  const byId = id => document.getElementById(id);

  // Shiny holds back outputs inside hidden elements until told they are visible.
  function setOpen(element, open) {
    element.classList.toggle('closed', !open);
    if (open) jQuery(element).trigger('shown');
  }
  const isOpen = element => !element.classList.contains('closed');

  // Photos beside a single tree's details. Each is as wide as the strip.
  const photoInView = strip => Math.round(strip.scrollLeft / strip.clientWidth);
  function updatePhotoControls(strip) {
    const frame = strip.parentElement, count = frame.querySelector('.photo-count');
    if (!count) return;
    const index = photoInView(strip), last = strip.children.length - 1;
    count.textContent = `${index + 1} of ${last + 1}`;
    frame.querySelector('[data-target="-1"]').disabled = index <= 0;
    frame.querySelector('[data-target="1"]').disabled = index >= last;
  }
  document.addEventListener('scroll', event => {        // scroll events do not bubble
    if (event.target.matches && event.target.matches('.photo-strip')) {
      updatePhotoControls(event.target);
    }
  }, true);

  const actions = {
    dismiss(id) { byId(id).remove(); },
    dock(id) { setOpen(byId(id), !isOpen(byId(id))); },
    layout(state) {
      setOpen(byId('layout'), state === 'open');
      if (state === 'open') byId('layout').querySelector('button').focus();
    },
    tab(value) {
      setOpen(byId('right'), true);
      document.querySelector(`#tabs a[data-value="${value}"]`).click();
    },
    tool(name) {
      TreeMap.setTool(name);
      document.querySelectorAll('[data-action="tool"]').forEach(button =>
        button.classList.toggle('on', button.dataset.target === name));
    },
    zoom(step) { TreeMap.zoomBy(Number(step)); },
    photo(step) {
      const strip = document.querySelector('.photo-strip');
      const next = photoInView(strip) + Number(step);
      strip.scrollTo({ left: next * strip.clientWidth, behavior: 'smooth' });
    }
  };

  function closeMenus(except) {
    document.querySelectorAll('details.menu[open]').forEach(menu => {
      if (menu !== except) menu.open = false;
    });
  }

  // Two quick clicks in one spot are a double-click on whatever the first one hit. The
  // browser's own dblclick event would name the second, which may have moved there since.
  const DOUBLE_CLICK_MS = 500;
  const DOUBLE_CLICK_PIXELS = 6;
  // A click on the chosen row lets go of it and zooms out, so it first waits this long for a
  // second click, which would open the details instead.
  const LET_GO_MS = 300;
  let lastClick = null, lettingGo = null;

  function sendClick(button, event) {
    const byPointer = event.detail > 0;       // keyboard clicks have no position to compare
    const isDouble = byPointer && lastClick && event.timeStamp - lastClick.time < DOUBLE_CLICK_MS &&
      Math.hypot(event.clientX - lastClick.x, event.clientY - lastClick.y) < DOUBLE_CLICK_PIXELS;
    const { input, doubleInput, value } = isDouble ? lastClick.data : button.dataset;
    const target = isDouble && doubleInput ? doubleInput : input;
    const send = () => Shiny.setInputValue(target, value, { priority: 'event' });
    clearTimeout(lettingGo);
    if (byPointer && !isDouble && doubleInput && button.classList.contains('focus')) {
      lettingGo = setTimeout(send, LET_GO_MS);
    } else {
      send();
    }
    lastClick = isDouble || !byPointer || !doubleInput ? null : {
      time: event.timeStamp, x: event.clientX, y: event.clientY,
      data: { input, doubleInput, value }
    };
  }

  document.addEventListener('click', event => {
    const button = event.target.closest('[data-action], [data-input]');
    if (button && button.dataset.action) actions[button.dataset.action](button.dataset.target);
    if (button && button.dataset.input) sendClick(button, event);
    const summary = event.target.closest('summary');
    closeMenus(summary && summary.parentElement);
  });

  // Report only choices made by hand. Shiny also reports its own updates to the picker, and
  // answering those would let two quick changes chase each other forever.
  document.addEventListener('change', event => {
    if (event.target.id === 'hood') {
      Shiny.setInputValue('hood_choice', event.target.value, { priority: 'event' });
    }
  });

  document.addEventListener('keydown', event => {
    if (event.key !== 'Escape') return;
    closeMenus();
    if (isOpen(byId('layout'))) actions.layout('close');
  });

  // Bring the chosen neighborhood into view, unless it already is.
  function showChosenRank() {
    const focus = document.querySelector('.rank.focus');
    if (!focus) return;
    const list = focus.closest('.ranks');
    const top = focus.offsetTop - list.scrollTop;
    if (top < 0 || top + focus.offsetHeight > list.clientHeight) {
      list.scrollTop = focus.offsetTop - list.clientHeight / 2;
    }
  }

  function highlightRank({ id }) {
    document.querySelectorAll('.rank').forEach(row =>
      row.classList.toggle('focus', row.dataset.value === String(id)));
    showChosenRank();
  }

  document.addEventListener('DOMContentLoaded', () => {
    Shiny.addCustomMessageHandler('paint-trees', TreeMap.paint);
    Shiny.addCustomMessageHandler('highlight-rank', highlightRank);
    jQuery(document).on('shown.bs.tab', showChosenRank);
    new MutationObserver(changes => {
      const drawn = changes.some(change => [...change.addedNodes].some(node =>
        node.nodeType === Node.ELEMENT_NODE && (node.matches('.ranks') || node.querySelector('.ranks'))));
      if (drawn) showChosenRank();
    }).observe(byId('right'), { childList: true, subtree: true });

    if (window.innerWidth < NARROW_SCREEN) {
      setOpen(byId('left'), false);
      setOpen(byId('right'), false);
    }
  });
})();
