/* ==========================================================================
   Percolation Labs Docs Interactivity — UFS / Recollect
   Theme persistence, scroll-spy TOC, mobile nav, tabs, and clipboard copy.
   ========================================================================== */

(function () {
  "use strict";

  const THEME_KEY = "percolation-labs-theme";

  /* 1. Theme toggle + localStorage persistence */
  function getPreferredTheme() {
    try {
      const saved = localStorage.getItem(THEME_KEY);
      if (saved === "light" || saved === "dark") return saved;
    } catch (_) {
      /* Ignore storage access errors in private contexts */
    }
    if (window.matchMedia && window.matchMedia("(prefers-color-scheme: dark)").matches) {
      return "dark";
    }
    return "light";
  }

  function applyTheme(theme) {
    document.documentElement.setAttribute("data-theme", theme);
    const btn = document.getElementById("theme-toggle");
    if (btn) {
      const next = theme === "dark" ? "light" : "dark";
      btn.setAttribute("aria-label", "Switch to " + next + " theme");
      btn.setAttribute("title", "Switch to " + next + " theme");
    }
  }

  applyTheme(getPreferredTheme());

  const themeBtn = document.getElementById("theme-toggle");
  if (themeBtn) {
    themeBtn.addEventListener("click", function () {
      const current = document.documentElement.getAttribute("data-theme") === "dark" ? "dark" : "light";
      const next = current === "dark" ? "light" : "dark";
      applyTheme(next);
      try {
        localStorage.setItem(THEME_KEY, next);
      } catch (_) {
        /* Ignore storage errors */
      }
    });
  }

  /* 2. Responsive Mobile Navigation Drawer */
  const menuBtn = document.getElementById("mobile-menu-btn");
  const sidebar = document.getElementById("sidebar");
  const backdrop = document.getElementById("sidebar-backdrop");

  function setDrawerOpen(open) {
    if (!sidebar || !backdrop || !menuBtn) return;
    sidebar.classList.toggle("is-open", open);
    backdrop.classList.toggle("is-open", open);
    menuBtn.setAttribute("aria-expanded", open ? "true" : "false");
  }

  if (menuBtn) {
    menuBtn.addEventListener("click", function () {
      const isOpen = sidebar && sidebar.classList.contains("is-open");
      setDrawerOpen(!isOpen);
    });
  }

  if (backdrop) {
    backdrop.addEventListener("click", function () {
      setDrawerOpen(false);
    });
  }

  document.addEventListener("keydown", function (e) {
    if (e.key === "Escape") setDrawerOpen(false);
  });

  if (sidebar) {
    sidebar.querySelectorAll("a").forEach(function (link) {
      link.addEventListener("click", function () {
        setDrawerOpen(false);
      });
    });
  }

  /* 3. Sticky Sidebar TOC Scroll-Spy (IntersectionObserver) */
  const tocLinks = Array.from(document.querySelectorAll(".toc-link[href^='#']"));
  const sections = tocLinks
    .map(function (link) {
      const id = link.getAttribute("href").slice(1);
      return document.getElementById(id);
    })
    .filter(Boolean);

  function setActiveToc(id) {
    tocLinks.forEach(function (link) {
      const active = link.getAttribute("href") === "#" + id;
      link.classList.toggle("is-active", active);
      if (active) {
        link.setAttribute("aria-current", "location");
      } else {
        link.removeAttribute("aria-current");
      }
    });
  }

  if (sections.length > 0 && "IntersectionObserver" in window) {
    const visible = new Map();
    const observer = new IntersectionObserver(
      function (entries) {
        entries.forEach(function (entry) {
          visible.set(entry.target.id, entry.isIntersecting ? entry.boundingClientRect.top : Infinity);
        });
        let bestId = null;
        let bestTop = Infinity;
        visible.forEach(function (top, id) {
          if (top < bestTop) {
            bestTop = top;
            bestId = id;
          }
        });
        if (bestId) {
          setActiveToc(bestId);
        }
      },
      {
        rootMargin: "-80px 0px -60% 0px",
        threshold: [0, 0.25, 0.6],
      }
    );

    sections.forEach(function (sec) {
      observer.observe(sec);
    });
  } else if (sections.length > 0) {
    setActiveToc(sections[0].id);
  }

  /* 4. Interactive Accessible Tabs */
  document.querySelectorAll("[data-tabs]").forEach(function (container) {
    const tabs = Array.from(container.querySelectorAll("[role='tab']"));
    const panels = Array.from(container.querySelectorAll("[role='tabpanel']"));

    function activateTab(targetTab, focusTab) {
      const targetId = targetTab.getAttribute("aria-controls");
      tabs.forEach(function (tab) {
        const selected = tab === targetTab;
        tab.setAttribute("aria-selected", selected ? "true" : "false");
        tab.setAttribute("tabindex", selected ? "0" : "-1");
      });
      panels.forEach(function (panel) {
        panel.hidden = panel.id !== targetId;
      });
      if (focusTab) targetTab.focus();
    }

    tabs.forEach(function (tab, idx) {
      tab.addEventListener("click", function () {
        activateTab(tab, false);
      });

      tab.addEventListener("keydown", function (e) {
        if (e.key === "ArrowRight") {
          e.preventDefault();
          activateTab(tabs[(idx + 1) % tabs.length], true);
        } else if (e.key === "ArrowLeft") {
          e.preventDefault();
          activateTab(tabs[(idx - 1 + tabs.length) % tabs.length], true);
        } else if (e.key === "Home") {
          e.preventDefault();
          activateTab(tabs[0], true);
        } else if (e.key === "End") {
          e.preventDefault();
          activateTab(tabs[tabs.length - 1], true);
        }
      });
    });
  });

  /* 5. Copy-to-Clipboard Buttons on All Code Blocks */
  function copyText(text) {
    if (navigator.clipboard && navigator.clipboard.writeText) {
      return navigator.clipboard.writeText(text);
    }
    return new Promise(function (resolve, reject) {
      try {
        const ta = document.createElement("textarea");
        ta.value = text;
        ta.setAttribute("readonly", "");
        ta.style.position = "fixed";
        ta.style.opacity = "0";
        document.body.appendChild(ta);
        ta.select();
        document.execCommand("copy");
        document.body.removeChild(ta);
        resolve();
      } catch (err) {
        reject(err);
      }
    });
  }

  document.querySelectorAll(".code-block").forEach(function (block) {
    const btn = block.querySelector(".copy-btn");
    const code = block.querySelector("pre code");
    if (!btn || !code) return;

    btn.addEventListener("click", function () {
      const raw = code.innerText.replace(/\n$/, "");
      copyText(raw).then(function () {
        const original = btn.textContent;
        btn.textContent = "Copied";
        btn.classList.add("is-copied");
        window.setTimeout(function () {
          btn.textContent = original;
          btn.classList.remove("is-copied");
        }, 1600);
      });
    });
  });

  /* 6. BotBoard Artifact Viewer (docs/botboard/schematic.svg | schematic.json | board.html) */
  const SVG_NS = "http://www.w3.org/2000/svg";

  function svgEl(tag, attrs, text) {
    const el = document.createElementNS(SVG_NS, tag);
    if (attrs) {
      Object.keys(attrs).forEach(function (k) {
        el.setAttribute(k, String(attrs[k]));
      });
    }
    if (text !== undefined) el.textContent = text;
    return el;
  }

  function escapeHtml(str) {
    return String(str)
      .replace(/&/g, "&amp;")
      .replace(/</g, "&lt;")
      .replace(/>/g, "&gt;")
      .replace(/"/g, "&quot;");
  }

  function computeEdgePath(src, dst, edge) {
    const sx = src.x + src.w / 2 + (edge.fromOffset || 0);
    const sy = src.y + src.h / 2;
    const dx = dst.x + dst.w / 2 + (edge.toOffset || 0);
    const dy = dst.y + dst.h / 2;
    const sameRow = Math.abs(sy - dy) < 40;

    if (sameRow) {
      const leftToRight = src.x < dst.x;
      const x1 = leftToRight ? src.x + src.w : src.x;
      const x2 = leftToRight ? dst.x : dst.x + dst.w;
      const y1 = sy;
      const y2 = dy;
      return {
        d: "M " + x1 + " " + y1 + " L " + x2 + " " + y2,
        lx: (x1 + x2) / 2,
        ly: (y1 + y2) / 2 - 16,
      };
    }

    const down = sy < dy;
    const x1 = sx;
    const y1 = down ? src.y + src.h : src.y;
    const x2 = dx;
    const y2 = down ? dst.y : dst.y + dst.h;
    const midY = (y1 + y2) / 2;
    return {
      d: "M " + x1 + " " + y1 + " C " + x1 + " " + midY + ", " + x2 + " " + midY + ", " + x2 + " " + y2,
      lx: (x1 + x2) / 2,
      ly: midY,
    };
  }

  function renderInteractiveSchematic(data, canvas, inspector, statusPill, resetBtn) {
    const nodesById = new Map();
    data.nodes.forEach(function (n) {
      nodesById.set(n.id, n);
    });

    if (statusPill && data.totals) {
      statusPill.textContent =
        "Source: docs/botboard/schematic.json · " +
        data.totals.botboard_modules +
        " modules · " +
        data.totals.tracked_files +
        " tracked files";
    }

    const svg = svgEl("svg", {
      class: "bb-schematic-svg",
      viewBox: data.viewBox || "0 0 860 468",
      role: "img",
      "aria-label": data.title || "BotBoard Surface Schematic",
    });

    const defs = svgEl("defs");
    const marker = svgEl("marker", {
      id: "bb-arrow",
      viewBox: "0 0 10 10",
      refX: "8.5",
      refY: "5",
      markerWidth: "6",
      markerHeight: "6",
      orient: "auto-start-reverse",
    });
    marker.appendChild(svgEl("path", { d: "M 0 1 L 10 5 L 0 9 z", fill: "var(--muted)" }));

    const markerActive = svgEl("marker", {
      id: "bb-arrow-active",
      viewBox: "0 0 10 10",
      refX: "8.5",
      refY: "5",
      markerWidth: "6",
      markerHeight: "6",
      orient: "auto-start-reverse",
    });
    markerActive.appendChild(svgEl("path", { d: "M 0 1 L 10 5 L 0 9 z", fill: "var(--accent-ink)" }));

    defs.appendChild(marker);
    defs.appendChild(markerActive);
    svg.appendChild(defs);

    const edgesLayer = svgEl("g", { class: "bb-edges-layer" });
    const nodesLayer = svgEl("g", { class: "bb-nodes-layer" });
    svg.appendChild(edgesLayer);
    svg.appendChild(nodesLayer);

    const edgeEls = [];
    data.edges.forEach(function (edge) {
      const src = nodesById.get(edge.from);
      const dst = nodesById.get(edge.to);
      if (!src || !dst) return;

      const geom = computeEdgePath(src, dst, edge);
      const g = svgEl("g", { class: "bb-edge", "data-from": edge.from, "data-to": edge.to });
      const path = svgEl("path", { d: geom.d, "marker-end": "url(#bb-arrow)" });
      g.appendChild(path);

      const labelW = Math.max(76, edge.label.length * 6.4 + 14);
      g.appendChild(
        svgEl("rect", {
          class: "bb-edge-pill",
          x: (geom.lx - labelW / 2).toFixed(1),
          y: (geom.ly - 10).toFixed(1),
          width: labelW.toFixed(1),
          height: "20",
          rx: "4",
        })
      );
      g.appendChild(
        svgEl(
          "text",
          {
            x: geom.lx.toFixed(1),
            y: (geom.ly + 3.5).toFixed(1),
            "text-anchor": "middle",
            fill: "var(--muted)",
            "font-family": "var(--font-mono)",
            "font-size": "10",
          },
          edge.label
        )
      );

      edgesLayer.appendChild(g);
      edgeEls.push({ edge: edge, el: g, path: path });
    });

    const nodeEls = [];
    data.nodes.forEach(function (node) {
      const g = svgEl("g", {
        class: "bb-node",
        "data-id": node.id,
        tabindex: "0",
        role: "button",
        "aria-label": node.label + " (" + node.files + " files)",
      });

      g.appendChild(
        svgEl("rect", {
          class: "bb-node-box",
          x: node.x,
          y: node.y,
          width: node.w,
          height: node.h,
          rx: "9",
        })
      );

      g.appendChild(
        svgEl(
          "text",
          {
            x: node.x + 14,
            y: node.y + 24,
            fill: "var(--accent-ink)",
            "font-family": "var(--font-mono)",
            "font-size": "10.5",
            "font-weight": "600",
          },
          node.module
        )
      );

      g.appendChild(
        svgEl(
          "text",
          {
            x: node.x + node.w - 14,
            y: node.y + 24,
            "text-anchor": "end",
            fill: "var(--muted)",
            "font-family": "var(--font-mono)",
            "font-size": "10.5",
          },
          node.files + " files"
        )
      );

      g.appendChild(
        svgEl(
          "text",
          {
            x: node.x + 14,
            y: node.y + 49,
            fill: "var(--ink)",
            "font-family": "var(--font-sans)",
            "font-size": "13.5",
            "font-weight": "600",
          },
          node.label
        )
      );

      const firstIface = node.interfaces && node.interfaces[0] ? node.interfaces[0] : "";
      g.appendChild(
        svgEl(
          "text",
          {
            x: node.x + 14,
            y: node.y + 70,
            fill: "var(--muted)",
            "font-family": "var(--font-mono)",
            "font-size": "10.2",
          },
          firstIface
        )
      );

      nodesLayer.appendChild(g);
      nodeEls.push({ node: node, el: g });
    });

    const defaultInspectorHtml = inspector ? inspector.innerHTML : "";
    let selectedId = null;

    function selectNode(id) {
      selectedId = id;
      if (resetBtn) resetBtn.hidden = !id;

      if (!id) {
        nodeEls.forEach(function (n) {
          n.el.classList.remove("is-selected", "is-connected", "is-dimmed");
        });
        edgeEls.forEach(function (e) {
          e.el.classList.remove("is-highlighted", "is-dimmed");
          e.path.setAttribute("marker-end", "url(#bb-arrow)");
        });
        if (inspector) inspector.innerHTML = defaultInspectorHtml;
        return;
      }

      const activeNode = nodesById.get(id);
      if (!activeNode) return;

      const connectedIds = new Set([id]);
      const relatedEdges = [];

      edgeEls.forEach(function (item) {
        const hit = item.edge.from === id || item.edge.to === id;
        item.el.classList.toggle("is-highlighted", hit);
        item.el.classList.toggle("is-dimmed", !hit);
        item.path.setAttribute("marker-end", hit ? "url(#bb-arrow-active)" : "url(#bb-arrow)");
        if (hit) {
          connectedIds.add(item.edge.from);
          connectedIds.add(item.edge.to);
          relatedEdges.push(item.edge);
        }
      });

      nodeEls.forEach(function (item) {
        const isSelf = item.node.id === id;
        const isConn = !isSelf && connectedIds.has(item.node.id);
        item.el.classList.toggle("is-selected", isSelf);
        item.el.classList.toggle("is-connected", isConn);
        item.el.classList.toggle("is-dimmed", !isSelf && !isConn);
      });

      if (inspector) {
        const ifaceChips = (activeNode.interfaces || [])
          .map(function (f) {
            return '<span class="bb-chip">' + escapeHtml(f) + "</span>";
          })
          .join("");

        const crossingsHtml = relatedEdges
          .map(function (e) {
            const dir = e.from === id ? "&rarr; " + escapeHtml(e.to) : "&larr; " + escapeHtml(e.from);
            return (
              "<li><code>" +
              dir +
              "</code> (<strong>" +
              escapeHtml(e.label) +
              "</strong>): " +
              escapeHtml(e.contract) +
              "</li>"
            );
          })
          .join("");

        inspector.innerHTML =
          '<div class="bb-inspector-head">' +
          '<h3 class="bb-inspector-title">' +
          escapeHtml(activeNode.label) +
          "</h3>" +
          '<div class="bb-inspector-meta">' +
          '<span class="endpoint-badge">module: ' +
          escapeHtml(activeNode.module) +
          "</span>" +
          '<span class="endpoint-badge">' +
          escapeHtml(activeNode.files) +
          " files</span>" +
          "</div>" +
          "</div>" +
          '<p style="margin:0;font-size:0.88rem;color:var(--muted);">' +
          escapeHtml(activeNode.summary) +
          "</p>" +
          '<div class="bb-inspector-grid">' +
          '<div class="bb-inspector-block"><h4>Owns</h4><p>' +
          escapeHtml(activeNode.owns) +
          "</p></div>" +
          '<div class="bb-inspector-block"><h4>Must Not Own</h4><p>' +
          escapeHtml(activeNode.must_not_own) +
          "</p></div>" +
          '<div class="bb-inspector-block"><h4>Key Contracts &amp; Entrypoints</h4><div class="bb-chip-list">' +
          ifaceChips +
          "</div></div>" +
          '<div class="bb-inspector-block"><h4>Surface Crossings (' +
          relatedEdges.length +
          ')</h4><ul class="bb-crossing-list">' +
          crossingsHtml +
          "</ul></div>" +
          "</div>";
      }
    }

    nodeEls.forEach(function (item) {
      item.el.addEventListener("click", function () {
        selectNode(selectedId === item.node.id ? null : item.node.id);
      });
      item.el.addEventListener("keydown", function (e) {
        if (e.key === "Enter" || e.key === " ") {
          e.preventDefault();
          selectNode(selectedId === item.node.id ? null : item.node.id);
        }
      });
    });

    if (resetBtn) {
      resetBtn.addEventListener("click", function () {
        selectNode(null);
      });
    }

    canvas.innerHTML = "";
    canvas.appendChild(svg);
  }

  function initBotBoardViewer() {
    const canvas = document.getElementById("bb-schematic-canvas");
    const inspector = document.getElementById("bb-inspector");
    const statusPill = document.getElementById("bb-schematic-source");
    const resetBtn = document.getElementById("bb-reset-btn");
    const snapshotMount = document.getElementById("bb-snapshot-mount");

    if (canvas) {
      /* Auto-detect optional custom docs/botboard/schematic.svg first */
      fetch("botboard/schematic.svg", { cache: "no-cache" })
        .then(function (res) {
          if (!res.ok) throw new Error("no custom svg");
          return res.text();
        })
        .then(function (svgText) {
          if (svgText.indexOf("<svg") === -1) throw new Error("not svg");
          canvas.innerHTML = '<div class="bb-custom-svg-wrap">' + svgText + "</div>";
          if (statusPill) {
            statusPill.textContent = "Source: docs/botboard/schematic.svg (custom drop-in)";
          }
          if (inspector) {
            inspector.innerHTML =
              '<p style="margin:0;font-size:0.88rem;color:var(--muted);">Rendering custom <code>docs/botboard/schematic.svg</code>. Structured module metadata remains available in <a href="botboard/schematic.json">docs/botboard/schematic.json</a>.</p>';
          }
        })
        .catch(function () {
          fetch("botboard/schematic.json", { cache: "no-cache" })
            .then(function (res) {
              if (!res.ok) throw new Error("failed to fetch schematic.json");
              return res.json();
            })
            .then(function (data) {
              renderInteractiveSchematic(data, canvas, inspector, statusPill, resetBtn);
            })
            .catch(function () {
              canvas.innerHTML =
                '<p style="margin:0;color:var(--muted);font-size:0.88rem;">Open over HTTP (or GitHub Pages) to load <code>docs/botboard/schematic.json</code> interactively.</p>';
            });
        });
    }

    /* Probe optional docs/botboard/board.html snapshot */
    if (snapshotMount) {
      fetch("botboard/board.html", { cache: "no-cache" })
        .then(function (res) {
          if (!res.ok) throw new Error("no board snapshot");
          const ct = (res.headers.get("content-type") || "").toLowerCase();
          return res.text().then(function (text) {
            return { ct: ct, text: text };
          });
        })
        .then(function (payload) {
          if (payload.text.indexOf("<html") === -1 && payload.text.indexOf("<!DOCTYPE") === -1) {
            throw new Error("not html snapshot");
          }
          snapshotMount.innerHTML =
            '<div class="bb-snapshot-bar">' +
            '<span class="bb-status-pill">Loaded: docs/botboard/board.html</span>' +
            '<a class="qs-pill" href="botboard/board.html" target="_blank" rel="noopener noreferrer">Open full screen &nearr;</a>' +
            "</div>" +
            '<iframe class="bb-snapshot-frame" src="botboard/board.html" sandbox="allow-scripts allow-same-origin" title="BotBoard static snapshot"></iframe>';
        })
        .catch(function () {
          /* Keep the crisp ready-to-drop instructions card already rendered in HTML */
        });
    }
  }

  initBotBoardViewer();
})();
