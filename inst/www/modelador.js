/* modelador: drag and drop interface for the model builder tabs. */
(function () {
  if (window.modeladorLoaded) { return; }
  window.modeladorLoaded = true;

  var CFG = {};        /* dom_id -> zone configuration */
  var INSTANCES = {};  /* dom_id -> SortableJS instance */
  var PAYLOADS = {};   /* ns -> last payload received */
  var MENU = null;
  var draggedRecently = false;
  var dragging = false;

  function el(tag, cls, text) {
    var e = document.createElement(tag);
    if (cls) { e.className = cls; }
    if (text !== undefined && text !== null) { e.textContent = text; }
    return e;
  }

  function byId(id) { return document.getElementById(id); }

  function chipId(node) { return node.getAttribute('data-chip-id'); }

  function zoneChildren(node) {
    if (!node) { return []; }
    return Array.prototype.slice.call(node.children).filter(function (c) {
      return c.hasAttribute('data-chip-id');
    });
  }

  function zoneOf(node) {
    while (node && node !== document.body) {
      if (node.id && CFG[node.id]) { return CFG[node.id]; }
      node = node.parentNode;
    }
    return null;
  }

  function findZone(ns, name) {
    var found = null;
    Object.keys(CFG).forEach(function (k) {
      var z = CFG[k];
      if (z.ns === ns && z.name === name) { found = z; }
    });
    return found;
  }

  function payloadFor(z) { return z ? PAYLOADS[z.ns] : null; }

  function send(ns, name, value) {
    if (window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue(ns + name, JSON.stringify(value), { priority: 'event' });
    }
  }

  function changed(ns) {
    var payload = {};
    Object.keys(CFG).forEach(function (k) {
      var z = CFG[k];
      if (z.ns !== ns || z.source) { return; }
      var node = byId(z.dom_id);
      payload[z.name] = node ? zoneChildren(node).map(chipId) : [];
    });
    if (window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue(ns + 'zones', JSON.stringify(payload), { priority: 'event' });
    }
  }

  function renderItem(spec) {
    var item = el('div', 'modelador-item modelador-item-' + (spec.kind || 'var'));
    item.setAttribute('data-chip-id', spec.id);
    item.appendChild(el('span', 'modelador-item-label', spec.label));
    if (spec.sublabel) { item.appendChild(el('span', 'modelador-item-sub', spec.sublabel)); }
    if (spec.actions && spec.actions.length) {
      var wrap = el('span', 'modelador-item-actions');
      spec.actions.forEach(function (a) {
        var b = el('button', 'modelador-no-drag modelador-mini-btn', a.label);
        b.setAttribute('data-action', a.id);
        b.setAttribute('data-chip-id', spec.id);
        wrap.appendChild(b);
      });
      item.appendChild(wrap);
    }
    return item;
  }

  function initZone(z) {
    var node = byId(z.dom_id);
    if (!node || typeof Sortable === 'undefined') { return; }
    if (INSTANCES[z.dom_id]) {
      try { INSTANCES[z.dom_id].destroy(); } catch (e) { /* ignore */ }
    }
    INSTANCES[z.dom_id] = Sortable.create(node, {
      group: { name: z.group, pull: z.source ? 'clone' : true, put: true },
      sort: !z.source,
      animation: 120,
      draggable: '.modelador-item',
      filter: '.modelador-no-drag',
      preventOnFilter: false,
      onStart: function () { dragging = true; },
      onEnd: function () {
        dragging = false;
        draggedRecently = true;
        setTimeout(function () { draggedRecently = false; }, 600);
        changed(z.ns);
      }
    });
  }

  function bindFilter(p) {
    if (!p.filterId) { return; }
    var f = byId(p.filterId);
    if (!f || f.getAttribute('data-modelador-bound')) { return; }
    f.setAttribute('data-modelador-bound', '1');
    f.addEventListener('input', function () {
      var target = null;
      p.zones.forEach(function (z) { if (z.name === 'palette') { target = byId(z.dom_id); } });
      if (!target) { return; }
      var q = (f.value || '').toLowerCase();
      zoneChildren(target).forEach(function (c) {
        var txt = (c.textContent || '').toLowerCase();
        c.style.display = (q === '' || txt.indexOf(q) >= 0) ? '' : 'none';
      });
    });
  }

  function closeMenu() {
    if (MENU && MENU.parentNode) { MENU.parentNode.removeChild(MENU); }
    MENU = null;
  }

  function applyTransform(z, item, transformId) {
    var p = payloadFor(z);
    var transforms = (p && p.transforms) || [];
    var t = null;
    transforms.forEach(function (x) { if (x.id === transformId) { t = x; } });
    if (!t) { return; }
    var chip = item.getAttribute('data-chip-id') || '';
    var v = chip.split('::')[0];
    var newChip = v + '::' + transformId;
    item.setAttribute('data-chip-id', newChip);
    var lab = item.querySelector('.modelador-item-label');
    if (lab) {
      lab.textContent = transformId === 'none' ? v : t.label.replace('{v}', v);
    }
    send(z.ns, 'transform', { zone: z.name, chip: chip, transform: transformId });
  }

  function removeChip(z, item) {
    var chip = item.getAttribute('data-chip-id');
    if (item.parentNode) { item.parentNode.removeChild(item); }
    send(z.ns, 'remove', { zone: z.name, chip: chip });
  }

  function openMenu(ev, item, z) {
    closeMenu();
    var p = payloadFor(z);
    var transforms = (p && p.transforms) || [];
    var v = (item.getAttribute('data-chip-id') || '').split('::')[0];
    var menu = el('div', 'modelador-menu');
    menu.appendChild(el('div', 'modelador-menu-title', 'Transform ' + v));
    transforms.forEach(function (t) {
      var label = t.id === 'none' ? 'no transformation' : t.label.replace('{v}', v);
      var b = el('button', 'modelador-menu-item', label);
      b.addEventListener('click', function () {
        applyTransform(z, item, t.id);
        closeMenu();
      });
      menu.appendChild(b);
    });
    var rem = el('button', 'modelador-menu-item modelador-menu-danger', 'Remove variable');
    rem.addEventListener('click', function () {
      removeChip(z, item);
      closeMenu();
    });
    menu.appendChild(rem);
    document.body.appendChild(menu);
    var x = Math.min(ev.clientX, window.innerWidth - menu.offsetWidth - 12);
    var y = Math.min(ev.clientY, window.innerHeight - menu.offsetHeight - 12);
    menu.style.left = Math.max(6, x) + 'px';
    menu.style.top = Math.max(6, y) + 'px';
    MENU = menu;
  }

  function bindEvents() {
    document.addEventListener('contextmenu', function (ev) {
      var item = ev.target.closest ? ev.target.closest('.modelador-item') : null;
      if (!item) { return; }
      var z = zoneOf(item);
      if (!z) { return; }
      var p = payloadFor(z);
      if (!p || !p.transforms || !p.transforms.length) { return; }
      ev.preventDefault();
      openMenu(ev, item, z);
    });

    document.addEventListener('click', function (ev) {
      var btn = ev.target.closest ? ev.target.closest('[data-action]') : null;
      if (btn) {
        ev.preventDefault();
        ev.stopPropagation();
        var z = zoneOf(btn);
        var action = btn.getAttribute('data-action');
        if (action === 'remove') {
          var item = btn.closest('.modelador-item');
          if (item && z) { removeChip(z, item); }
        } else if (z) {
          send(z.ns, 'action', { id: btn.getAttribute('data-chip-id'), action: action });
        }
        return;
      }
      closeMenu();
      if (draggedRecently || dragging) { return; }
      var chip = ev.target.closest ? ev.target.closest('.modelador-item') : null;
      if (!chip) { return; }
      var zone = zoneOf(chip);
      if (!zone || !zone.source || !zone.clickTarget) { return; }
      var target = findZone(zone.ns, zone.clickTarget);
      if (!target) { return; }
      var node = byId(target.dom_id);
      if (!node) { return; }
      node.appendChild(chip.cloneNode(true));
      changed(zone.ns);
    });

    document.addEventListener('keydown', function (ev) {
      if (ev.key === 'Escape') { closeMenu(); }
    });
  }

  function register() {
    Shiny.addCustomMessageHandler('modelador_render', function (p) {
      if (!p || !p.zones) { return; }
      PAYLOADS[p.ns] = p;
      p.zones.forEach(function (z) {
        z.ns = p.ns;
        CFG[z.dom_id] = z;
        var node = byId(z.dom_id);
        if (node) {
          while (node.firstChild) { node.removeChild(node.firstChild); }
          (z.items || []).forEach(function (spec) { node.appendChild(renderItem(spec)); });
        }
        initZone(z);
      });
      bindFilter(p);
      changed(p.ns);
    });
    bindEvents();
  }

  window.__modelador = { CFG: CFG, PAYLOADS: PAYLOADS, state: function () { return { CFG: CFG, PAYLOADS: PAYLOADS }; } };

  function boot() {
    if (window.Shiny && window.Shiny.addCustomMessageHandler) {
      register();
      return;
    }
    var tries = 0;
    var iv = setInterval(function () {
      if (window.Shiny && window.Shiny.addCustomMessageHandler) {
        clearInterval(iv);
        register();
      } else if (++tries > 200) {
        clearInterval(iv);
      }
    }, 50);
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', boot);
  } else {
    boot();
  }
}());
