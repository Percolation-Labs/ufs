/* Percolation Labs Documentation Interactivity — UFS (Recollect) */
(function () {
  'use strict';

  var THEME_KEY = 'percolation-labs-theme';
  var root = document.documentElement;

  /* 1. Theme Persistence & Toggle */
  function getSavedTheme() {
    try {
      var stored = localStorage.getItem(THEME_KEY);
      if (stored === 'dark' || stored === 'light') return stored;
    } catch (_) {}
    return 'light';
  }

  function applyTheme(theme) {
    if (theme === 'dark') root.setAttribute('data-theme', 'dark');
    else root.removeAttribute('data-theme');
    var btn = document.getElementById('theme-toggle');
    if (btn) {
      var isDark = theme === 'dark';
      btn.setAttribute('aria-pressed', String(isDark));
      btn.setAttribute('aria-label', isDark ? 'Switch to light theme' : 'Switch to dark theme');
      btn.setAttribute('title', isDark ? 'Switch to light theme' : 'Switch to dark theme');
    }
  }

  applyTheme(getSavedTheme());
  var themeBtn = document.getElementById('theme-toggle');
  if (themeBtn) {
    themeBtn.addEventListener('click', function () {
      var next = root.getAttribute('data-theme') === 'dark' ? 'light' : 'dark';
      applyTheme(next);
      try { localStorage.setItem(THEME_KEY, next); } catch (_) {}
    });
  }

  /* 2. Mobile Sidebar Collapse */
  var menuBtn = document.getElementById('mobile-menu-btn');
  var sidebar = document.getElementById('sidebar-toc');
  function setMenuOpen(open) {
    if (!sidebar || !menuBtn) return;
    sidebar.classList.toggle('is-open', open);
    menuBtn.setAttribute('aria-expanded', String(open));
  }
  if (menuBtn && sidebar) {
    menuBtn.addEventListener('click', function () {
      setMenuOpen(!sidebar.classList.contains('is-open'));
    });
    sidebar.addEventListener('click', function (e) {
      if (e.target && e.target.closest('a')) setMenuOpen(false);
    });
    document.addEventListener('keydown', function (e) {
      if (e.key === 'Escape' && sidebar.classList.contains('is-open')) {
        setMenuOpen(false);
        menuBtn.focus();
      }
    });
  }

  /* 3. Scroll-Spy for Right-Hand On This Page TOC */
  var tocLinks = Array.prototype.slice.call(document.querySelectorAll('.toc-link[href^="#"]'));
  if (tocLinks.length > 0) {
    var sections = tocLinks
      .map(function (link) { return document.getElementById(link.getAttribute('href').slice(1)); })
      .filter(Boolean);

    function setActiveToc(id) {
      if (!id) return;
      tocLinks.forEach(function (link) {
        var match = link.getAttribute('href') === '#' + id;
        link.classList.toggle('is-active', match);
        if (match) link.setAttribute('aria-current', 'location');
        else link.removeAttribute('aria-current');
      });
    }

    if (sections[0]) setActiveToc(sections[0].id);

    if ('IntersectionObserver' in window && sections.length > 0) {
      var visible = new Map();
      var observer = new IntersectionObserver(
        function (entries) {
          entries.forEach(function (entry) { visible.set(entry.target.id, entry.isIntersecting); });
          for (var i = 0; i < sections.length; i++) {
            if (visible.get(sections[i].id)) {
              setActiveToc(sections[i].id);
              return;
            }
          }
        },
        { rootMargin: '-84px 0px -58% 0px', threshold: [0, 0.15, 0.5] }
      );
      sections.forEach(function (sec) { observer.observe(sec); });
    }
  }

  /* 4. Accessible Interactive Tab Panels */
  document.querySelectorAll('[data-tabs]').forEach(function (group) {
    var tabs = Array.prototype.slice.call(group.querySelectorAll('[role="tab"]'));
    var panels = Array.prototype.slice.call(group.querySelectorAll('[role="tabpanel"]'));

    function activateTab(tab, focusTab) {
      var targetId = tab.getAttribute('aria-controls');
      tabs.forEach(function (t) {
        var selected = t === tab;
        t.setAttribute('aria-selected', String(selected));
        t.setAttribute('tabindex', selected ? '0' : '-1');
      });
      panels.forEach(function (p) { p.hidden = p.id !== targetId; });
      if (focusTab) tab.focus();
    }

    tabs.forEach(function (tab, index) {
      tab.addEventListener('click', function () { activateTab(tab, false); });
      tab.addEventListener('keydown', function (e) {
        var nextIndex = null;
        if (e.key === 'ArrowRight') nextIndex = (index + 1) % tabs.length;
        else if (e.key === 'ArrowLeft') nextIndex = (index - 1 + tabs.length) % tabs.length;
        else if (e.key === 'Home') nextIndex = 0;
        else if (e.key === 'End') nextIndex = tabs.length - 1;
        if (nextIndex !== null) {
          e.preventDefault();
          activateTab(tabs[nextIndex], true);
        }
      });
    });
  });

  /* 5. Copy-to-Clipboard */
  var copyIconSvg =
    '<svg viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.5" aria-hidden="true">' +
    '<rect x="5" y="5" width="8.5" height="8.5" rx="1.5"></rect>' +
    '<path d="M11 5V3.5A1.5 1.5 0 0 0 9.5 2h-6A1.5 1.5 0 0 0 2 3.5v6A1.5 1.5 0 0 0 3.5 11H5"></path>' +
    '</svg>';
  var checkIconSvg =
    '<svg viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.8" aria-hidden="true">' +
    '<path d="M3.2 8.4 6.4 11.6 12.8 4.8" stroke-linecap="round" stroke-linejoin="round"></path>' +
    '</svg>';

  function copyText(text) {
    if (navigator.clipboard && window.isSecureContext) {
      return navigator.clipboard.writeText(text).catch(function () {});
    }
    var ta = document.createElement('textarea');
    ta.value = text;
    ta.setAttribute('readonly', '');
    ta.style.position = 'fixed';
    ta.style.opacity = '0';
    document.body.appendChild(ta);
    ta.select();
    try { document.execCommand('copy'); } finally { document.body.removeChild(ta); }
    return Promise.resolve();
  }

  function wireCopyButton(btn, getText) {
    btn.innerHTML = copyIconSvg + '<span>Copy</span>';
    btn.addEventListener('click', function () {
      var text = getText().trim();
      if (!text) return;
      copyText(text).then(function () {
        btn.classList.add('is-copied');
        btn.innerHTML = checkIconSvg + '<span>Copied</span>';
        window.clearTimeout(btn._copyTimer);
        btn._copyTimer = window.setTimeout(function () {
          btn.classList.remove('is-copied');
          btn.innerHTML = copyIconSvg + '<span>Copy</span>';
        }, 1800);
      });
    });
  }

  document.querySelectorAll('[data-copy-target]').forEach(function (btn) {
    var targetId = btn.getAttribute('data-copy-target');
    wireCopyButton(btn, function () {
      var el = document.getElementById(targetId);
      return el ? el.textContent : '';
    });
  });

  document.querySelectorAll('.code-block').forEach(function (block) {
    var pre = block.querySelector('pre');
    if (!pre) return;
    var header = block.querySelector('.code-header');
    if (!header || header.querySelector('.copy-btn')) return;
    var btn = document.createElement('button');
    btn.type = 'button';
    btn.className = 'copy-btn';
    btn.setAttribute('aria-label', 'Copy code to clipboard');
    header.appendChild(btn);
    wireCopyButton(btn, function () { return pre.textContent || ''; });
  });

  /* 6. BotBoard Artifact Viewer (UFS schematic.json + board.html) */
  var bbCanvas = document.getElementById('bb-schematic-canvas');
  var bbInspector = document.getElementById('bb-inspector');
  var bbSourceBadge = document.getElementById('bb-schematic-source');
  var bbStatsBadge = document.getElementById('bb-schematic-stats');
  var bbResetBtn = document.getElementById('bb-reset-selection');
  var bbSnapshotSlot = document.getElementById('bb-snapshot-slot');

  function escapeHtml(str) {
    return String(str)
      .replace(/&/g, '&amp;')
      .replace(/</g, '&lt;')
      .replace(/>/g, '&gt;')
      .replace(/"/g, '&quot;');
  }

  function svgEl(tag, attrs, text) {
    var el = document.createElementNS('http://www.w3.org/2000/svg', tag);
    if (attrs) {
      Object.keys(attrs).forEach(function (k) { el.setAttribute(k, String(attrs[k])); });
    }
    if (text !== undefined) el.textContent = text;
    return el;
  }

  function renderUfsSchematic(data) {
    if (!bbCanvas || !data || !Array.isArray(data.nodes)) return;
    var nodesById = {};
    data.nodes.forEach(function (n) { nodesById[n.id] = n; });
    var edges = Array.isArray(data.edges) ? data.edges : [];

    if (bbSourceBadge) bbSourceBadge.textContent = 'docs/botboard/schematic.json';
    if (bbStatsBadge && data.totals) {
      bbStatsBadge.textContent =
        data.totals.botboard_modules + ' modules · ' +
        edges.length + ' surface crossings · ' +
        data.totals.tracked_files + ' tracked files';
    }

    var svg = svgEl('svg', {
      class: 'bb-svg',
      viewBox: data.viewBox || '0 0 860 468',
      role: 'img',
      'aria-label': data.title || 'UFS Surface Schematic'
    });

    var defs = svgEl('defs');
    var mk = svgEl('marker', { id: 'bb-arrow', viewBox: '0 0 10 10', refX: '8.5', refY: '5', markerWidth: '6', markerHeight: '6', orient: 'auto-start-reverse' });
    mk.appendChild(svgEl('path', { d: 'M 0 1 L 10 5 L 0 9 z', fill: 'var(--muted)' }));
    var mkA = svgEl('marker', { id: 'bb-arrow-active', viewBox: '0 0 10 10', refX: '8.5', refY: '5', markerWidth: '6', markerHeight: '6', orient: 'auto-start-reverse' });
    mkA.appendChild(svgEl('path', { d: 'M 0 1 L 10 5 L 0 9 z', fill: 'var(--accent)' }));
    defs.appendChild(mk);
    defs.appendChild(mkA);
    svg.appendChild(defs);

    var edgeLayer = svgEl('g');
    var nodeLayer = svgEl('g');
    svg.appendChild(edgeLayer);
    svg.appendChild(nodeLayer);

    var edgeItems = [];
    edges.forEach(function (edge) {
      var src = nodesById[edge.from];
      var dst = nodesById[edge.to];
      if (!src || !dst) return;
      var sx = src.x + src.w / 2 + (edge.fromOffset || 0);
      var sy = src.y + src.h / 2;
      var dx = dst.x + dst.w / 2 + (edge.toOffset || 0);
      var dy = dst.y + dst.h / 2;
      var d, lx, ly;
      if (Math.abs(sy - dy) < 40) {
        var ltr = src.x < dst.x;
        var x1 = ltr ? src.x + src.w : src.x;
        var x2 = ltr ? dst.x : dst.x + dst.w;
        d = 'M ' + x1 + ' ' + sy + ' L ' + x2 + ' ' + dy;
        lx = (x1 + x2) / 2;
        ly = (sy + dy) / 2 - 12;
      } else {
        var down = sy < dy;
        var y1 = down ? src.y + src.h : src.y;
        var y2 = down ? dst.y : dst.y + dst.h;
        var midY = (y1 + y2) / 2;
        d = 'M ' + sx + ' ' + y1 + ' C ' + sx + ' ' + midY + ', ' + dx + ' ' + midY + ', ' + dx + ' ' + y2;
        lx = (sx + dx) / 2;
        ly = midY;
      }
      var g = svgEl('g', { class: 'bb-edge' });
      var p = svgEl('path', { d: d, fill: 'none', stroke: 'var(--muted)', 'stroke-width': '1.4', 'marker-end': 'url(#bb-arrow)' });
      g.appendChild(p);
      g.appendChild(svgEl('text', { x: lx.toFixed(1), y: (ly - 4).toFixed(1), 'text-anchor': 'middle', fill: 'var(--muted)', 'font-size': '10', class: 'svg-mono' }, edge.label || ''));
      edgeLayer.appendChild(g);
      edgeItems.push({ edge: edge, el: g, path: p });
    });

    var nodeItems = [];
    var selectedId = null;

    function selectNode(id) {
      selectedId = id;
      if (bbResetBtn) bbResetBtn.hidden = !id;
      var connected = {};
      if (id) connected[id] = true;
      edgeItems.forEach(function (it) {
        var rel = !id || it.edge.from === id || it.edge.to === id;
        if (id && rel) { connected[it.edge.from] = true; connected[it.edge.to] = true; }
        it.el.classList.toggle('is-dimmed', Boolean(id && !rel));
        it.el.classList.toggle('is-highlighted', Boolean(id && rel));
        it.path.setAttribute('marker-end', id && rel ? 'url(#bb-arrow-active)' : 'url(#bb-arrow)');
      });
      nodeItems.forEach(function (it) {
        it.el.classList.toggle('is-selected', it.node.id === id);
        it.el.classList.toggle('is-dimmed', Boolean(id && !connected[it.node.id]));
      });
      if (!bbInspector) return;
      if (!id || !nodesById[id]) {
        bbInspector.innerHTML =
          '<div class="bb-inspector-head"><h3 class="bb-inspector-title">Select a module above to inspect its surface boundary</h3><span class="bb-pill">UFS Surface Map</span></div>' +
          '<p class="bb-inspector-desc" style="margin-bottom:0;">Click any module box to highlight its surface crossings, ownership boundary, what it must not own, and its public <code>.mli</code> interfaces.</p>';
        return;
      }
      var n = nodesById[id];
      var ifaces = (n.interfaces || []).map(function (f) { return '<li><code>' + escapeHtml(f) + '</code></li>'; }).join('');
      var relEdges = edges.filter(function (e) { return e.from === id || e.to === id; }).map(function (e) {
        return '<li><code>' + escapeHtml(e.from) + ' &rarr; ' + escapeHtml(e.to) + '</code>: ' + escapeHtml(e.label || '') + '</li>';
      }).join('');
      bbInspector.innerHTML =
        '<div class="bb-inspector-head"><h3 class="bb-inspector-title">' + escapeHtml(n.label) + '</h3><span class="bb-pill is-accent">' + escapeHtml(n.module || n.id) + ' · ' + (n.files || 0) + ' files</span></div>' +
        '<p class="bb-inspector-desc">' + escapeHtml(n.summary || '') + '</p>' +
        '<div class="bb-inspector-grid">' +
          '<div class="bb-inspector-box"><p class="bb-inspector-label">Owns</p><p class="bb-inspector-desc" style="margin:0;">' + escapeHtml(n.owns || '') + '</p></div>' +
          '<div class="bb-inspector-box"><p class="bb-inspector-label">Must Not Own</p><p class="bb-inspector-desc" style="margin:0;">' + escapeHtml(n.must_not_own || '') + '</p></div>' +
          '<div class="bb-inspector-box"><p class="bb-inspector-label">Key Interfaces</p><ul class="bb-inspector-list">' + ifaces + '</ul></div>' +
          '<div class="bb-inspector-box"><p class="bb-inspector-label">Surface Crossings</p><ul class="bb-inspector-list">' + (relEdges || '<li>None</li>') + '</ul></div>' +
        '</div>';
    }

    data.nodes.forEach(function (node) {
      var isSurface = node.tier === 'surface';
      var g = svgEl('g', { class: 'bb-node', tabindex: '0', role: 'button', 'aria-label': node.label });
      g.appendChild(svgEl('rect', {
        class: 'bb-node-box',
        x: node.x, y: node.y, width: node.w, height: node.h, rx: '9',
        fill: isSurface ? 'var(--accent-soft)' : 'var(--surface)',
        stroke: isSurface ? 'var(--accent)' : 'var(--border)',
        'stroke-width': '1.5'
      }));
      g.appendChild(svgEl('text', { x: node.x + 12, y: node.y + 22, fill: 'var(--accent-ink)', 'font-size': '10.5', 'font-weight': '600', class: 'svg-mono' }, node.module || node.id));
      g.appendChild(svgEl('text', { x: node.x + node.w - 12, y: node.y + 22, 'text-anchor': 'end', fill: 'var(--muted)', 'font-size': '10', class: 'svg-mono' }, (node.files || 0) + ' files'));
      g.appendChild(svgEl('text', { x: node.x + 12, y: node.y + 46, fill: 'var(--ink)', 'font-size': '13.5', 'font-weight': '700' }, node.label));
      g.appendChild(svgEl('text', { x: node.x + 12, y: node.y + 66, fill: 'var(--muted)', 'font-size': '11' }, (node.tier || '').toUpperCase()));
      g.addEventListener('click', function () { selectNode(selectedId === node.id ? null : node.id); });
      g.addEventListener('keydown', function (e) {
        if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); selectNode(selectedId === node.id ? null : node.id); }
      });
      nodeLayer.appendChild(g);
      nodeItems.push({ node: node, el: g });
    });

    if (bbResetBtn) bbResetBtn.addEventListener('click', function () { selectNode(null); });
    bbCanvas.innerHTML = '';
    bbCanvas.appendChild(svg);
  }

  if (bbCanvas && typeof fetch === 'function') {
    fetch('botboard/schematic.svg', { cache: 'no-cache' })
      .then(function (r) { if (!r.ok) throw new Error(); return r.text(); })
      .then(function (txt) {
        if (txt.indexOf('<svg') === -1) throw new Error();
        bbCanvas.innerHTML = txt;
        if (bbSourceBadge) bbSourceBadge.textContent = 'docs/botboard/schematic.svg';
      })
      .catch(function () {
        fetch('botboard/schematic.json', { cache: 'no-cache' })
          .then(function (r) { if (!r.ok) throw new Error(); return r.json(); })
          .then(renderUfsSchematic)
          .catch(function () {
            bbCanvas.innerHTML = '<p class="tab-panel-desc" style="margin:0;">Open over HTTP or GitHub Pages to load <code>docs/botboard/schematic.json</code>.</p>';
          });
      });
  }

  if (bbSnapshotSlot && typeof fetch === 'function') {
    fetch('botboard/board.html', { cache: 'no-cache' })
      .then(function (r) { if (!r.ok) throw new Error(); return r.text(); })
      .then(function (txt) {
        if (txt.indexOf('<html') === -1 && txt.indexOf('<!DOCTYPE') === -1) throw new Error();
        bbSnapshotSlot.innerHTML =
          '<div class="bb-toolbar"><span class="bb-pill is-accent">docs/botboard/board.html</span>' +
          '<a class="btn btn-secondary" href="botboard/board.html" target="_blank" rel="noopener noreferrer">Open full screen &nearr;</a></div>' +
          '<div class="bb-snapshot-frame-wrap"><iframe class="bb-snapshot-frame" src="botboard/board.html" sandbox="allow-scripts allow-same-origin" title="BotBoard Snapshot"></iframe></div>';
      })
      .catch(function () {});
  }
})();
