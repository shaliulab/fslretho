// Light / dark theme (button #theme_toggle of the top bar; colours in styles.css, under html[data-theme="dark"]).
// Applied as soon as this script runs (in the head), so the page does not flash light first. Each browser
// remembers its choice; if the browser blocks the storage, the theme still switches but is not remembered.
(function () {
  var KEY = 'fslretho-theme';
  function stored() {
    try { return window.localStorage.getItem(KEY); } catch (e) { return null; }
  }
  function store(theme) {
    try { window.localStorage.setItem(KEY, theme); } catch (e) { /* storage blocked: not remembered */ }
  }
  function apply(theme) {
    var dark = theme === 'dark';
    document.documentElement.setAttribute('data-theme', dark ? 'dark' : 'light');
    var button = document.getElementById('theme_toggle');
    if (button) {
      button.setAttribute('aria-pressed', dark ? 'true' : 'false');
      button.title = dark ? 'Dark theme: switch it off (light theme)' : 'Dark theme: switch it on';
    }
  }
  // the server draws the plots with the colours of the theme shown (input fsl_theme, see R/dark_plots.R)
  function tell(theme) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('fsl_theme', theme);
  }
  apply(stored() === 'dark' ? 'dark' : 'light');
  $(function () { apply(document.documentElement.getAttribute('data-theme')); });
  $(document).on('shiny:connected', function () { tell(document.documentElement.getAttribute('data-theme')); });
  $(document).on('click', '#theme_toggle', function () {
    var theme = document.documentElement.getAttribute('data-theme') === 'dark' ? 'light' : 'dark';
    apply(theme);
    store(theme);
    tell(theme);
  });
})();

// Keep the dropdown menus of the top bar (scoring parameters, binning, downloads)
// inside the window: if a menu would overflow on the right, shift it to the left.
$(document).on('shown.bs.dropdown', '.navbar .dropdown', function () {
  var menu = $(this).children('.dropdown-menu');
  menu.css('left', '0px');
  var overflow = menu[0].getBoundingClientRect().right - (window.innerWidth - 10);
  if (overflow > 0) menu.css('left', (-overflow) + 'px');
});

// Clicking inside a dropdown block (sliders, buttons) must not close it
$(document).on('click', '.navbar .dropdown-menu .fsl-dropdown', function (e) {
  e.stopPropagation();
});

// "Close all" button above the notifications (warnings, errors, information)
// whenever more than one is shown
$(function () {
  var update = function () {
    var panel = document.getElementById('shiny-notification-panel');
    if (!panel) return;
    var n = panel.querySelectorAll('.shiny-notification').length;
    var button = document.getElementById('fsl-close-notifications');
    if (n > 1 && !button) {
      button = document.createElement('button');
      button.id = 'fsl-close-notifications';
      button.className = 'btn btn-default btn-sm';
      button.innerHTML = '&times; Close all';
      button.addEventListener('click', function () {
        $(panel).find('.shiny-notification').each(function () {
          var close = $(this).find('.shiny-notification-close');
          if (close.length) close.click(); else $(this).remove();
        });
      });
      panel.insertBefore(button, panel.firstChild);
    } else if (n <= 1 && button) {
      button.remove();
    }
  };
  new MutationObserver(update).observe(document.body, { childList: true, subtree: true });
});

// Load tab: the flies to load (see flies_table and loadDataServer).
// The selection is sent as {token, ids}: the token tells the server which table it comes from.
(function () {
  function send(table) {
    var ids = $(table).find('input.fsl-fly-select:checked').map(function () { return this.value; }).get();
    Shiny.setInputValue(table.dataset.input, { token: table.dataset.token, ids: ids }, { priority: 'event' });
    var boxes = $(table).find('input.fsl-fly-select');
    var all = boxes.length > 0 && boxes.filter(':checked').length === boxes.length;
    $('button.fsl-flies-toggle[data-table="' + table.id + '"]').text(all ? 'Deselect all' : 'Select all');
  }
  $(document).on('change', 'table.fsl-flies input.fsl-fly-select', function () {
    send($(this).closest('table')[0]);
  });
  // (de)select all: deselect if every fly is selected, select all otherwise
  $(document).on('click', 'button.fsl-flies-toggle', function () {
    var table = document.getElementById(this.dataset.table);
    if (!table) return;
    var boxes = $(table).find('input.fsl-fly-select');
    boxes.prop('checked', boxes.filter(':checked').length !== boxes.length);
    send(table);
  });
})();

// Raw tab: the snapshot closest to the mouse is shown next to it while hovering the plots
// (the server fills .fsl-snapshot-tip when the option is ticked and leaves it empty otherwise)
$(document).on('mousemove', '.fsl-snapshot-hover', function (e) {
  var tip = document.querySelector('.fsl-snapshot-tip');
  if (!tip) return;
  if (!tip.innerHTML.trim()) { tip.style.display = 'none'; return; }
  tip.style.display = 'block';
  var gap = 16;
  var left = e.clientX + gap;
  var top = e.clientY + gap;
  if (left + tip.offsetWidth > window.innerWidth - 10) left = e.clientX - gap - tip.offsetWidth;
  if (top + tip.offsetHeight > window.innerHeight - 10) top = Math.max(10, window.innerHeight - 10 - tip.offsetHeight);
  tip.style.left = Math.max(10, left) + 'px';
  tip.style.top = top + 'px';
});
$(document).on('mouseleave', '.fsl-snapshot-hover', function () {
  var tip = document.querySelector('.fsl-snapshot-tip');
  if (tip) tip.style.display = 'none';
});

// Reload button: its tooltip says what it loads (the metadata file, the library selection or the session)
Shiny.addCustomMessageHandler('fsl-reload-title', function (title) {
  $('#reload').attr('title', title).attr('aria-label', title);
});
// A saved session opened: the metadata file uploaded before is no longer in use, so its name is cleared
Shiny.addCustomMessageHandler('fsl-clear-file-input', function (id) {
  var input = $('#' + id);
  input.val('');
  input.closest('.input-group').find('input[type=text]').val('');
  $('#' + id + '_progress').css('visibility', 'hidden').find('.progress-bar').css('width', '0%');
});
// Enable or disable a button, e.g. Stop while nothing is being linked or loaded
Shiny.addCustomMessageHandler('fsl-disable', function (m) {
  $('#' + m.id).prop('disabled', m.disabled);
});

// Plot filters (esquisse): the days are whole numbers, filtered with a list of the days present (see coerce_columns).
// datamods lists them in the order they appear in the data: show them in increasing order (0, 1, 2, ..., 10).
// The id of a filter ends with the column name in hexadecimal: 646179 is "day".
$(document).on('shiny:bound', function (e) {
  var el = e.target;
  if (!el || !/filter-data-filter_646179$/.test(el.id) || !el.selectize) return;
  var s = el.selectize;
  var values = Object.keys(s.options).sort(function (a, b) { return Number(a) - Number(b); });
  values.forEach(function (v, i) { s.options[v].$order = i; });
  s.settings.sortField = '$order';
  var items = s.items.slice().sort(function (a, b) { return Number(a) - Number(b); });
  s.items = items;
  s.refreshItems();
  s.refreshOptions(false);
});
