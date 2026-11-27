(function () {
  'use strict';
  if (window.__summaryContextLayoutInitialized) return;
  window.__summaryContextLayoutInitialized = true;

  var rafId = null;
  var observer = null;
  var contextSizeObserver = null;
  var observedTargets = [];

  function isVisible(el) {
    if (!el) return false;
    if (el.hidden) return false;
    var style;
    try {
      style = window.getComputedStyle(el);
    } catch (err) {
      return true;
    }
    if (!style) return true;
    return style.display !== 'none' && style.visibility !== 'hidden' && style.opacity !== '0';
  }

  function measureReservedTop(pane) {
    if (!pane || !pane.style) return null;

    if (window.matchMedia && window.matchMedia('(max-width: 980px)').matches) {
      return '';
    }

    var section = pane.querySelector('.summary-context-section');
    if (!section || !isVisible(section)) {
      return '16px';
    }

    var sectionRect = section.getBoundingClientRect();
    var paneRect = pane.getBoundingClientRect();
    var reserve = Math.ceil(Math.max(16, (sectionRect.bottom - paneRect.top) + 6));
    return String(reserve) + 'px';
  }

  function updateAllPanes() {
    var panes = document.querySelectorAll('.app-main-pane-search-results');
    var measurements = [];
    for (var i = 0; i < panes.length; i += 1) {
      measurements.push({ pane: panes[i], value: measureReservedTop(panes[i]) });
    }
    for (var j = 0; j < measurements.length; j += 1) {
      if (measurements[j].value === '') {
        measurements[j].pane.style.removeProperty('--summary-context-reserved-top');
      } else if (measurements[j].value !== null) {
        measurements[j].pane.style.setProperty('--summary-context-reserved-top', measurements[j].value);
      }
    }
  }

  function scheduleUpdate() {
    if (rafId !== null) return;
    rafId = window.requestAnimationFrame(function () {
      rafId = null;
      updateAllPanes();
    });
  }

  var activeScopePortal = null;

  function setSectionScopeOpenState(disclosure, isOpen) {
    if (!disclosure || !disclosure.closest) return;
    var section = disclosure.closest('.summary-context-section');
    if (section) {
      section.classList.toggle('has-open-scope', !!isOpen);
    }
  }

  function positionScopePortal() {
    if (!activeScopePortal) return;
    var disclosure = activeScopePortal.disclosure;
    var panel = activeScopePortal.panel;
    if (!disclosure || !panel || !disclosure.isConnected || !disclosure.hasAttribute('open')) {
      restoreScopePortal();
      return;
    }
    var trigger = disclosure.querySelector('.summary-cross-species-scope-trigger') ||
      disclosure.querySelector('summary');
    if (!trigger) return;
    var rect = trigger.getBoundingClientRect();
    if (!rect || (!rect.width && !rect.height)) {
      disclosure.removeAttribute('open');
      restoreScopePortal();
      return;
    }
    var vw = window.innerWidth || document.documentElement.clientWidth || 1024;
    var vh = window.innerHeight || document.documentElement.clientHeight || 768;
    var panelWidth = Math.min(430, Math.max(240, vw - 24));
    var rightOffset = Math.max(12, Math.min(vw - panelWidth - 12, vw - rect.right));
    var leftPos = vw - rightOffset - panelWidth;
    var topPos = Math.min(vh - 80, rect.bottom + 8);
    panel.style.width = panelWidth + 'px';
    panel.style.left = Math.max(12, leftPos) + 'px';
    panel.style.right = 'auto';
    panel.style.top = Math.max(12, topPos) + 'px';
    var triggerCenter = rect.left + rect.width / 2;
    var caretRight = Math.max(18, Math.min(panelWidth - 28, (Math.max(12, leftPos) + panelWidth) - triggerCenter - 5));
    panel.style.setProperty('--scope-caret-right', caretRight + 'px');
  }

  function restoreScopePortal() {
    if (!activeScopePortal) return;
    var disclosure = activeScopePortal.disclosure;
    var panel = activeScopePortal.panel;
    activeScopePortal = null;
    setSectionScopeOpenState(disclosure, false);
    if (panel) {
      panel.classList.remove('is-portal-open');
      panel.style.removeProperty('width');
      panel.style.removeProperty('left');
      panel.style.removeProperty('right');
      panel.style.removeProperty('top');
      panel.style.removeProperty('--scope-caret-right');
      if (disclosure && disclosure.isConnected) {
        disclosure.appendChild(panel);
      } else if (panel.parentNode) {
        panel.parentNode.removeChild(panel);
      }
    }
  }

  function mountScopePortal(disclosure) {
    if (!disclosure) return;
    if (activeScopePortal && activeScopePortal.disclosure === disclosure) {
      positionScopePortal();
      return;
    }
    restoreScopePortal();
    var panel = disclosure.querySelector('.summary-cross-species-scope-panel');
    if (!panel || !document.body) return;
    activeScopePortal = { disclosure: disclosure, panel: panel };
    setSectionScopeOpenState(disclosure, true);
    panel.classList.add('is-portal-open');
    document.body.appendChild(panel);
    positionScopePortal();
  }

  function closeScopeDisclosures(except) {
    var openDisclosures = document.querySelectorAll('.summary-cross-species-scope[open]');
    for (var i = 0; i < openDisclosures.length; i += 1) {
      if (openDisclosures[i] !== except) {
        openDisclosures[i].removeAttribute('open');
        setSectionScopeOpenState(openDisclosures[i], false);
      }
    }
    if (activeScopePortal && activeScopePortal.disclosure !== except) {
      restoreScopePortal();
    }
  }

  function bindScopeDisclosures() {
    document.addEventListener('click', function (event) {
      var target = event && event.target ? event.target : null;
      if (activeScopePortal && activeScopePortal.panel && target && activeScopePortal.panel.contains(target)) {
        return;
      }
      var activeDisclosure = target && target.closest
        ? target.closest('.summary-cross-species-scope')
        : null;
      closeScopeDisclosures(activeDisclosure);
    });

    document.addEventListener('toggle', function (event) {
      var disclosure = event && event.target ? event.target : null;
      if (
        disclosure &&
        disclosure.matches &&
        disclosure.matches('.summary-cross-species-scope')
      ) {
        if (disclosure.hasAttribute('open')) {
          closeScopeDisclosures(disclosure);
          mountScopePortal(disclosure);
        } else {
          setSectionScopeOpenState(disclosure, false);
          if (activeScopePortal && activeScopePortal.disclosure === disclosure) {
            restoreScopePortal();
          }
        }
      }
    }, true);

    document.addEventListener('keydown', function (event) {
      if (!event || event.key !== 'Escape') return;
      var openDisclosure = document.querySelector('.summary-cross-species-scope[open]');
      if (!openDisclosure) return;
      openDisclosure.removeAttribute('open');
      restoreScopePortal();
      var trigger = openDisclosure.querySelector('summary');
      if (trigger && trigger.focus) trigger.focus();
      event.preventDefault();
    });

    window.addEventListener('resize', positionScopePortal, { passive: true });
    window.addEventListener('scroll', positionScopePortal, { passive: true, capture: true });
  }

  function bindObservers() {
    if (observer || typeof MutationObserver !== 'function') return;

    observedTargets = [
      document.getElementById('plot-container'),
      document.getElementById('ortho-plot-container'),
      document.getElementById('homo_context_section'),
      document.getElementById('ortho_context_section')
    ].filter(function (target) {
      return !!(target && target.nodeType === 1);
    });
    if (observedTargets.length === 0) return;

    observer = new MutationObserver(function () {
      scheduleUpdate();
    });
    if (typeof ResizeObserver === 'function') {
      contextSizeObserver = new ResizeObserver(scheduleUpdate);
    }

    observedTargets.forEach(function (target) {
      try {
        observer.observe(target, {
          childList: true,
          subtree: true
        });
      } catch (err) {}
      if (contextSizeObserver && target.classList.contains('summary-context-section')) {
        contextSizeObserver.observe(target);
      }
    });
  }

  function boot() {
    updateAllPanes();
    bindObservers();
    bindScopeDisclosures();

    window.addEventListener('resize', scheduleUpdate, { passive: true });
    window.addEventListener('orientationchange', scheduleUpdate, { passive: true });
    document.addEventListener('shown.bs.tab', scheduleUpdate);
    document.addEventListener('shiny:value', function (e) {
      var target = e && e.target ? e.target : null;
      if (!target || !target.closest) return;
      if (target.closest('#plot-container, #ortho-plot-container, #homo_context_section, #ortho_context_section')) scheduleUpdate();
    });

    // Extra passes after Shiny/UI paint bursts.
    window.setTimeout(scheduleUpdate, 0);
    window.setTimeout(scheduleUpdate, 120);
    window.setTimeout(scheduleUpdate, 300);
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', boot, { once: true });
  } else {
    boot();
  }

  document.addEventListener('visibilitychange', function () {
    if (document.hidden) {
      if (contextSizeObserver) {
        contextSizeObserver.disconnect();
        contextSizeObserver = null;
      }
      if (observer) {
        observer.disconnect();
        observer = null;
        observedTargets = [];
      }
      if (rafId !== null) {
        cancelAnimationFrame(rafId);
        rafId = null;
      }
      return;
    }
    bindObservers();
    scheduleUpdate();
  });
})();
