(function () {
  "use strict";

  var EDGE_TOLERANCE_PX = 2;
  var HYSTERESIS_PX = 24;
  var MIN_SCROLL_STEP_PX = 180;
  var initializedBars = new WeakSet();
  var refreshFrame = null;
  var resizeObserver = null;
  var mutationObserver = null;

  function measureFooterContent(row) {
    if (!row) return 0;
    var children = Array.prototype.slice.call(row.children);
    if (!children.length) return 0;
    return children.reduce(function (total, child) {
      return total + child.getBoundingClientRect().width;
    }, 0);
  }

  function measureHeaderContent(row) {
    if (!row) return 0;
    var identity = row.querySelector(".plot-card-identity");
    var actions = row.querySelector(".plot-card-actions");
    if (!identity && !actions) return row.scrollWidth || 0;

    // Measure leaf natural widths (scrollWidth of truncated text spans too)
    // so contentWidth is strictly identical whether .has-header-overflow is
    // currently active or inactive.
    var idWidth = 0;
    if (identity) {
      var idChildren = Array.prototype.slice.call(identity.children);
      idWidth = idChildren.reduce(function (sum, child) {
        var nameGroup = child.matches && child.matches(".plot-card-identity-name")
          ? child
          : (child.querySelector ? child.querySelector(".plot-card-identity-name") : null);
        if (nameGroup) {
          var parts = Array.prototype.slice.call(nameGroup.children);
          var groupW = parts.reduce(function (acc, p) {
            return acc + Math.max(p.scrollWidth || 0, p.getBoundingClientRect().width || 0);
          }, 0) + Math.max(0, parts.length - 1) * 4;
          return sum + groupW;
        }
        return sum + Math.max(child.scrollWidth || 0, child.getBoundingClientRect().width || 0);
      }, 0) + Math.max(0, idChildren.length - 1) * 5;
    }
    var actWidth = actions
      ? Math.max(actions.scrollWidth || 0, actions.getBoundingClientRect().width || 0)
      : 0;
    return idWidth + actWidth + 14;
  }

  var RAIL_CONFIGS = [
    {
      selector: ".plot-card-footer",
      overflowClass: "has-footer-overflow",
      viewportSelector: ".plot-card-footer-scroll",
      rowSelector: ".footer-row",
      prevSelector: ".plot-card-footer-nav-prev",
      nextSelector: ".plot-card-footer-nav-next",
      basePaddingPx: 24,
      measureContent: measureFooterContent
    },
    {
      selector: ".plot-card-header-shell",
      overflowClass: "has-header-overflow",
      viewportSelector: ".plot-card-header-scroll",
      rowSelector: ".plot-card-header-row",
      prevSelector: ".plot-card-header-nav-prev",
      nextSelector: ".plot-card-header-nav-next",
      basePaddingPx: 24,
      measureContent: measureHeaderContent
    }
  ];

  function prefersReducedMotion() {
    return window.matchMedia &&
      window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  }

  function railParts(bar, cfg) {
    return {
      viewport: bar.querySelector(cfg.viewportSelector),
      row: bar.querySelector(cfg.rowSelector),
      previous: bar.querySelector(cfg.prevSelector),
      next: bar.querySelector(cfg.nextSelector)
    };
  }

  function setControlVisible(button, visible) {
    if (!button) return;
    button.classList.toggle("is-visible", visible);
    button.disabled = !visible;
    button.tabIndex = visible ? 0 : -1;
    button.setAttribute("aria-hidden", visible ? "false" : "true");
  }

  function updateDirectionalControls(bar, cfg) {
    var parts = railParts(bar, cfg);
    if (!parts.viewport) return;

    var maxScrollLeft = Math.max(0, parts.viewport.scrollWidth - parts.viewport.clientWidth);
    var hasOverflow = bar.classList.contains(cfg.overflowClass) &&
      maxScrollLeft > EDGE_TOLERANCE_PX;
    var currentScrollLeft = Math.max(0, parts.viewport.scrollLeft);

    setControlVisible(
      parts.previous,
      hasOverflow && currentScrollLeft > EDGE_TOLERANCE_PX
    );
    setControlVisible(
      parts.next,
      hasOverflow && currentScrollLeft < maxScrollLeft - EDGE_TOLERANCE_PX
    );
  }

  function refreshBar(bar, cfg) {
    if (!bar || !bar.isConnected) return;

    var parts = railParts(bar, cfg);
    if (!parts.viewport) return;

    // Use a stable bar-width budget (independent of overflow padding/arrows)
    // plus hysteresis so toggling the overflow class can never oscillate.
    var availableWidth = Math.max(0, bar.clientWidth - cfg.basePaddingPx);
    if (availableWidth <= 0) return;

    var contentWidth = cfg.measureContent(parts.row);
    var wasOverflow = bar.classList.contains(cfg.overflowClass);
    var hasOverflow = wasOverflow
      ? contentWidth > availableWidth - HYSTERESIS_PX
      : contentWidth > availableWidth + EDGE_TOLERANCE_PX;

    if (hasOverflow !== wasOverflow) {
      bar.classList.toggle(cfg.overflowClass, hasOverflow);
      parts.viewport.tabIndex = hasOverflow ? 0 : -1;
      if (!hasOverflow) parts.viewport.scrollLeft = 0;
    }

    updateDirectionalControls(bar, cfg);
  }

  function scrollBar(bar, cfg, direction) {
    var parts = railParts(bar, cfg);
    if (!parts.viewport || !bar.classList.contains(cfg.overflowClass)) return;

    var step = Math.max(
      MIN_SCROLL_STEP_PX,
      Math.round(parts.viewport.clientWidth * 0.68)
    );
    parts.viewport.scrollBy({
      left: direction * step,
      behavior: prefersReducedMotion() ? "auto" : "smooth"
    });
  }

  function handleViewportKeydown(event, bar, cfg) {
    if (!bar.classList.contains(cfg.overflowClass)) return;

    if (event.key === "ArrowLeft") {
      event.preventDefault();
      scrollBar(bar, cfg, -1);
    } else if (event.key === "ArrowRight") {
      event.preventDefault();
      scrollBar(bar, cfg, 1);
    } else if (event.key === "Home") {
      event.preventDefault();
      railParts(bar, cfg).viewport.scrollTo({
        left: 0,
        behavior: prefersReducedMotion() ? "auto" : "smooth"
      });
    } else if (event.key === "End") {
      event.preventDefault();
      var viewport = railParts(bar, cfg).viewport;
      viewport.scrollTo({
        left: viewport.scrollWidth,
        behavior: prefersReducedMotion() ? "auto" : "smooth"
      });
    }
  }

  function initializeBar(bar, cfg) {
    if (!bar || initializedBars.has(bar)) return;

    var parts = railParts(bar, cfg);
    if (!parts.viewport) return;

    initializedBars.add(bar);
    parts.viewport.addEventListener("scroll", function () {
      updateDirectionalControls(bar, cfg);
    }, { passive: true });
    parts.viewport.addEventListener("keydown", function (event) {
      handleViewportKeydown(event, bar, cfg);
    });

    if (parts.previous) {
      parts.previous.addEventListener("click", function () {
        scrollBar(bar, cfg, -1);
      });
    }
    if (parts.next) {
      parts.next.addEventListener("click", function () {
        scrollBar(bar, cfg, 1);
      });
    }

    // Observe ONLY the outer bar (never the inner scroll viewport, whose width
    // changes when arrows show/hide and would create a ResizeObserver loop).
    if (resizeObserver) {
      resizeObserver.observe(bar);
    }

    refreshBar(bar, cfg);
  }

  function scanBars(root) {
    var scope = root && root.querySelectorAll ? root : document;

    RAIL_CONFIGS.forEach(function (cfg) {
      var bars = [];
      if (scope.matches && scope.matches(cfg.selector)) bars.push(scope);
      Array.prototype.push.apply(
        bars,
        Array.prototype.slice.call(scope.querySelectorAll(cfg.selector))
      );

      bars.forEach(function (bar) {
        initializeBar(bar, cfg);
        refreshBar(bar, cfg);
      });
    });
  }

  function scheduleRefresh() {
    if (refreshFrame !== null) return;
    refreshFrame = window.requestAnimationFrame(function () {
      refreshFrame = null;
      scanBars(document);
    });
  }

  function boot() {
    if ("ResizeObserver" in window) {
      resizeObserver = new ResizeObserver(function (entries) {
        entries.forEach(function (entry) {
          var target = entry.target;
          RAIL_CONFIGS.forEach(function (cfg) {
            if (target && target.matches && target.matches(cfg.selector)) {
              refreshBar(target, cfg);
            }
          });
        });
      });
    }

    if ("MutationObserver" in window && document.body) {
      mutationObserver = new MutationObserver(function (mutations) {
        var relevant = mutations.some(function (m) {
          if (!m.addedNodes || !m.addedNodes.length) return false;
          for (var i = 0; i < m.addedNodes.length; i += 1) {
            var node = m.addedNodes[i];
            if (node && node.nodeType === 1 && (
              (node.matches && (node.matches(".plot-transcript-card, .plot-card-header-shell, .plot-card-footer, .footer-row"))) ||
              (node.querySelector && node.querySelector(".plot-card-header-shell, .plot-card-footer, .footer-row"))
            )) {
              return true;
            }
          }
          return false;
        });
        if (relevant) scheduleRefresh();
      });
      mutationObserver.observe(document.body, { childList: true, subtree: true });
    }

    scanBars(document);

    if (window.jQuery) {
      window.jQuery(document)
        .off("shiny:idle.cgvFooterScrollControls")
        .on("shiny:idle.cgvFooterScrollControls", scheduleRefresh);
    }

    window.addEventListener("resize", function () {
      scheduleRefresh();
    }, { passive: true });

    if (document.fonts && document.fonts.ready) {
      document.fonts.ready.then(function () {
        scheduleRefresh();
      });
    }
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", boot, { once: true });
  } else {
    boot();
  }
})();
