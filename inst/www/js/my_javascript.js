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

// Plot filters (esquisse): columns of whole numbers (day, n_inactive, n_active, sd_shift_days, metadata such as
// reference_hour...) are filtered with a list of the values present (see coerce_columns and WHOLE_NUMBER_COLUMNS).
// datamods lists them in the order they appear in the data: show them in increasing order (0, 1, 2, ..., 10).
// The id of a filter ends with filter_ and the column name in hexadecimal (646179 is "day").
// A list with many values (more than 15, e.g. n_inactive with long bins) scrolls, and gets two links: All and None,
// to keep a few values with None and then typing them (the list searches as you type).
var FSL_FILTER_ID = /filter-data-filter_[0-9a-f]+$/;
var FSL_FILTER_MANY = 15;
$(document).on('shiny:bound', function (e) {
  var el = e.target;
  if (!el || !FSL_FILTER_ID.test(el.id) || !el.selectize) return;
  var s = el.selectize;
  var keys = Object.keys(s.options);
  var numeric = keys.length > 0 && keys.every(function (v) { return v.trim() !== '' && isFinite(Number(v)); });
  if (numeric) {
    var byNumber = function (a, b) { return Number(a) - Number(b); };
    keys.sort(byNumber).forEach(function (v, i) { s.options[v].$order = i; });
    s.settings.sortField = '$order';
    // the chips of the values kept, in that order too: added again, without telling shiny (the values do not change)
    var items = s.items.slice().sort(byNumber);
    s.clear(true);
    s.addItems(items, true);
    s.refreshOptions(false);
    s.close();
    s.blur();
  }
  // the box of the filter: its label and the list
  var $group = $(el).closest('.shiny-input-container').parent();
  if (keys.length > FSL_FILTER_MANY && $group.find('.fsl-filter-all').length === 0) {
    $group.addClass('fsl-filter-many');
    var $links = $('<span class="fsl-filter-links"></span>');
    var all = $('<a href="#" class="fsl-filter-all">All</a>').on('click', function (ev) {
      ev.preventDefault(); s.setValue(Object.keys(s.options).sort(numeric ? function (a, b) { return Number(a) - Number(b); } : undefined));
    });
    var none = $('<a href="#" class="fsl-filter-none">None</a>').on('click', function (ev) {
      ev.preventDefault(); s.clear(); s.focus();
    });
    $links.append(keys.length + ' values: ', all, ' · ', none);
    $group.find('label.control-label').first().after($links);
  }
});

// Plots with one value per fly (One value per fly, Groups, Sleep latency; see R/fly_hover.R). The server sends where each
// fly is drawn, in the units of the plot (message fsl-fly-layout), and shiny sends the coordinates of each plot with its
// image (shiny:value). Hovering a fly outlines it and dims the other flies, in that plot and in the other plots of the
// same tab, and shows a tooltip. Nothing goes to the server when the mouse moves.
(function () {
  var plots = {};  // by output id: {tab, kind, flies, tips, coordmap}

  function escapeHtml(s) {
    return String(s).replace(/[&<>"']/g, function (c) {
      return {'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;'}[c];
    });
  }
  function plot(id) { return plots[id] || (plots[id] = {flies: [], tips: {}}); }

  Shiny.addCustomMessageHandler('fsl-fly-layout', function (m) {
    var p = plot(m.plot);
    p.tab = m.tab; p.kind = m.kind; p.flies = m.flies || []; p.tips = m.tips || {};
  });
  $(document).on('shiny:value', function (e) {
    if (plots[e.name] || (e.value && e.value.coordmap)) plot(e.name).coordmap = e.value && e.value.coordmap;
  });

  // the panel of the plot, and from the units of the plot to CSS pixels of the image
  function geometry(id) {
    var p = plots[id];
    var el = document.getElementById(id);
    var img = el && el.querySelector('img');
    if (!p || !p.coordmap || !img || !img.clientWidth || !p.coordmap.panels || !p.coordmap.panels.length) return null;
    var cm = p.coordmap, panel = cm.panels[0], d = panel.domain, r = panel.range;
    var sx = img.clientWidth / (cm.dims.width || img.naturalWidth), sy = img.clientHeight / (cm.dims.height || img.naturalHeight);
    return {
      el: el, img: img,
      left: r.left * sx, right: r.right * sx, top: r.top * sy, bottom: r.bottom * sy,
      x: function (v) { return (r.left + (v - d.left) / (d.right - d.left) * (r.right - r.left)) * sx; },
      y: function (v) { return (r.bottom + (v - d.bottom) / (d.top - d.bottom) * (r.top - r.bottom)) * sy; },
      unit: Math.abs((r.right - r.left) / (d.right - d.left)) * sx
    };
  }

  // the fly under the mouse: the column of its bar, or the nearest point (within 12 px)
  function flyAt(id, x, y) {
    var p = plots[id], g = geometry(id);
    if (!g || x < g.left || x > g.right || y < g.top || y > g.bottom) return null;
    var best = null, bestD = Infinity;
    p.flies.forEach(function (f) {
      var d;
      if (p.kind === 'bar') d = Math.abs(g.x(f.x) - x) <= g.unit * 0.5 ? Math.abs(g.x(f.x) - x) : Infinity;
      else { var dx = g.x(f.x) - x, dy = g.y(f.y) - y; d = Math.sqrt(dx * dx + dy * dy); if (d > 12) d = Infinity; }
      if (d < bestD) { bestD = d; best = f; }
    });
    return best;
  }

  function clear(id) {
    var el = document.getElementById(id);
    if (!el) return;
    $(el).find('.fsl-fly-panel, .fsl-fly-tip').remove();
    $(el).removeClass('fsl-fly-hovering');
  }

  // outline the fly in a plot and dim the others (the outline casts a shadow over the rest of the panel)
  function outline(id, flyId) {
    clear(id);
    var p = plots[id], g = geometry(id);
    if (!g || !flyId) return;
    var f = null;
    p.flies.forEach(function (fly) { if (fly.id === flyId) f = fly; });
    if (!f) return;
    var panel = document.createElement('div');
    panel.className = 'fsl-fly-panel';
    var top = g.img.offsetTop, left = g.img.offsetLeft;
    $(panel).css({left: left + g.left, top: top + g.top, width: g.right - g.left, height: g.bottom - g.top});
    var mark = document.createElement('div');
    if (p.kind === 'bar') {
      var w = Math.max(g.unit * 0.85, 4), y0 = g.y(f.y0), y1 = g.y(f.y1);
      var t = Math.min(y0, y1), h = Math.max(Math.abs(y1 - y0), 3);
      mark.className = 'fsl-fly-mark fsl-fly-bar';
      $(mark).css({left: g.x(f.x) - w / 2 - g.left, top: t - g.top - (h === 3 ? 1.5 : 0), width: w, height: h});
    } else {
      mark.className = 'fsl-fly-mark fsl-fly-point';
      $(mark).css({left: g.x(f.x) - 9 - g.left, top: g.y(f.y) - 9 - g.top});
    }
    panel.appendChild(mark);
    if (getComputedStyle(g.el).position === 'static') g.el.style.position = 'relative';
    g.el.appendChild(panel);
    $(g.el).addClass('fsl-fly-hovering');
  }

  function tooltip(id, flyId, x, y) {
    var p = plots[id], g = geometry(id);
    var rows = p.tips[flyId];
    if (!g || !rows) return;
    var tip = document.createElement('div');
    tip.className = 'fsl-tooltip fsl-fly-tip';
    tip.innerHTML = rows.map(function (r) { return '<div><b>' + escapeHtml(r[0]) + ':</b> ' + escapeHtml(r[1]) + '</div>'; }).join('');
    g.el.appendChild(tip);
    // next to the mouse, inside the plot
    var left = g.img.offsetLeft + x + 15, top = g.img.offsetTop + y + 10;
    if (left + tip.offsetWidth > g.el.clientWidth) left = g.img.offsetLeft + x - tip.offsetWidth - 15;
    if (top + tip.offsetHeight > g.el.clientHeight) top = Math.max(0, g.el.clientHeight - tip.offsetHeight);
    $(tip).css({left: left, top: top});
  }

  var current = {};  // fly hovered, by tab
  function hover(tab, flyId, from, x, y) {
    if (current[tab] && current[tab].fly === flyId && current[tab].from === from && !flyId) return;
    current[tab] = {fly: flyId, from: from};
    Object.keys(plots).forEach(function (id) { if (plots[id].tab === tab) outline(id, flyId); });
    if (flyId) tooltip(from, flyId, x, y);
  }

  $(document).on('mousemove', '.shiny-plot-output img', function (e) {
    var el = this.parentElement, id = el.id, p = plots[id];
    if (!p || !p.tab) return;
    var rect = this.getBoundingClientRect();
    var x = e.clientX - rect.left, y = e.clientY - rect.top;
    var f = flyAt(id, x, y);
    hover(p.tab, f ? f.id : null, id, x, y);
  });
  $(document).on('mouseleave', '.shiny-plot-output img', function () {
    var p = plots[this.parentElement.id];
    if (p && p.tab) hover(p.tab, null, this.parentElement.id);
  });
  // a plot drawn again (other data, size or theme): its outline is gone
  $(document).on('shiny:value', function (e) { if (plots[e.name]) clear(e.name); });

  window.fslFlyHover = {plots: plots, flyAt: flyAt, hover: hover, geometry: geometry};
})();

// Right-click a plot > "Download data (CSV)": what the plot shows (see plot_data.R). Each plot with this menu has a hidden
// download link (.fsl-plot-data-link) whose data-plot is the id of the plot. Shift + right-click opens the menu of the
// browser instead (e.g. to copy or save the image).
(function () {
  var menu = null;
  function close() {
    if (menu) { menu.remove(); menu = null; }
  }
  function linkFor(target) {
    var links = document.querySelectorAll('a.fsl-plot-data-link');
    for (var i = 0; i < links.length; i++) {
      var plot = document.getElementById(links[i].getAttribute('data-plot'));
      if (plot && plot.contains(target)) return {link: links[i], plot: plot};
    }
    return null;
  }
  document.addEventListener('contextmenu', function (e) {
    if (e.shiftKey) { close(); return; }               // the browser's own menu
    if (menu && menu.contains(e.target)) return;
    var found = linkFor(e.target);
    close();
    if (!found || !found.plot.querySelector('img')) return;  // nothing drawn yet: the browser's menu
    e.preventDefault();
    menu = document.createElement('div');
    menu.className = 'fsl-plot-menu';
    menu.setAttribute('role', 'menu');
    var item = document.createElement('button');
    item.type = 'button';
    item.className = 'fsl-plot-menu-item';
    item.setAttribute('role', 'menuitem');
    item.innerHTML = '<i class="fa fa-download" aria-hidden="true"></i> Download data (CSV)';
    item.addEventListener('click', function () { found.link.click(); close(); });
    var hint = document.createElement('div');
    hint.className = 'fsl-plot-menu-hint';
    hint.textContent = 'Shift + right-click: menu of the browser';
    menu.appendChild(item);
    menu.appendChild(hint);
    document.body.appendChild(menu);
    var left = e.clientX, top = e.clientY;
    if (left + menu.offsetWidth > window.innerWidth) left = Math.max(0, window.innerWidth - menu.offsetWidth - 4);
    if (top + menu.offsetHeight > window.innerHeight) top = Math.max(0, window.innerHeight - menu.offsetHeight - 4);
    menu.style.left = left + 'px';
    menu.style.top = top + 'px';
    item.focus();
  });
  document.addEventListener('mousedown', function (e) { if (menu && !menu.contains(e.target)) close(); });
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape') close(); });
  window.addEventListener('scroll', close, true);
  window.addEventListener('resize', close);
})();

// 3.17.0: snapshot viewer, the metadata of the fly hovered (Show metadata on hover): the circles carry it in data-tip
(function () {
  function escapeTip(s) { return String(s).replace(/[&<>"']/g, function (c) { return {'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;'}[c]; }); }
  function hide(frame) { $(frame).find('.fsl-shot-tip').remove(); $(frame).find('.fsl-shot-hovered').removeClass('fsl-shot-hovered'); }
  $(document).on('mousemove', '.fsl-shot-fly[data-tip]', function (e) {
    var frame = $(this).closest('.fsl-shot-frame')[0];
    if (!frame) return;
    var tip = $(frame).find('.fsl-shot-tip')[0];
    if (!tip || tip.getAttribute('data-roi') !== this.getAttribute('data-roi')) {
      hide(frame);
      var rows = [];
      try { rows = JSON.parse(this.getAttribute('data-tip')); } catch (err) { return; }
      tip = document.createElement('div');
      tip.className = 'fsl-tooltip fsl-shot-tip';
      tip.setAttribute('data-roi', this.getAttribute('data-roi'));
      // the ROI, position and time (up to the row t) on top; the metadata under them, in two columns when long
      var line = function (r) { return '<div title="' + escapeTip(r[1]) + '"><b>' + escapeTip(r[0]) + ':</b> ' + escapeTip(r[1]) + '</div>'; };
      var head = 0;
      while (head < rows.length && rows[head][0] !== 't') head++;
      head = Math.min(rows.length, head + 1);
      var rest = rows.slice(head);
      tip.innerHTML = '<div class="fsl-shot-tip-head">' + rows.slice(0, head).map(line).join('') + '</div>' +
        (rest.length ? '<div class="fsl-shot-tip-meta' + (rest.length > 10 ? ' fsl-shot-tip-cols' : '') + '">' + rest.map(line).join('') + '</div>' : '');
      frame.appendChild(tip);
      $(this).addClass('fsl-shot-hovered');
    }
    // beside the cursor, on the side with more room (the fly hovered stays visible), and inside the picture
    var rect = frame.getBoundingClientRect();
    var x = e.clientX - rect.left, y = e.clientY - rect.top;
    var left = x < frame.clientWidth / 2 ? x + 20 : x - tip.offsetWidth - 20;
    left = Math.max(0, Math.min(left, frame.clientWidth - tip.offsetWidth));
    var top = Math.max(0, Math.min(y - tip.offsetHeight / 2, frame.clientHeight - tip.offsetHeight));
    $(tip).css({left: left, top: top});
  });
  $(document).on('mouseleave', '.fsl-shot-fly[data-tip]', function () {
    var frame = $(this).closest('.fsl-shot-frame')[0];
    if (frame) hide(frame);
  });
})();
