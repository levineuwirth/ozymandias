/* viz.js — Vega-Lite renderer with monochrome theming and dark-mode support.
 *
 * Finds every <script type="application/json" class="vega-spec"> embedded by
 * Filters.Viz, renders it into the parent .vega-container via Vega-Embed,
 * and re-renders whenever the site's light/dark theme changes.
 *
 * The site-level monochrome config is always applied; scripts should not
 * set colour-related Vega-Lite config keys — use encoding shape, strokeDash,
 * and opacity to distinguish series instead of hue.
 */
(function () {
  'use strict';

  // -------------------------------------------------------------------------
  // The monochrome Vega-Lite config, in the theme's own ink: each '{…}' is
  // put in when a chart is drawn (themeConfig) from the theme in force
  // (tokens.css, a site's theme.css), so a chart is set in what the page
  // is. Faces: --font-serif and --font-sans. Colors: --text for marks,
  // axes and labels, --text-muted for titles, --border for the grid, and
  // the series in turn --text, --text-muted, the midpoint of --text-muted
  // and --border-muted, --border-muted and --border.
  // -------------------------------------------------------------------------

  var CONFIG = {
    background: null,
    font: '{serif}',
    mark: { color: '{text}' },
    axis: {
      gridColor:   '{border}',
      gridOpacity: '{grid-opacity}',
      domainColor: '{text}',
      tickColor:   '{text}',
      labelColor:  '{text}',
      titleColor:  '{muted}',
      labelFont:   '{serif}',
      titleFont:   '{sans}',
      titleFontWeight: 'normal',
    },
    legend: {
      labelColor: '{text}',
      titleColor: '{muted}',
      labelFont:  '{serif}',
      titleFont:  '{sans}',
      titleFontWeight: 'normal',
    },
    title: {
      color:      '{text}',
      subtitleColor: '{muted}',
      font:       '{sans}',
      fontWeight: 'normal',
    },
    range: {
      category: ['{text}', '{muted}', '{between}', '{border-muted}', '{border}'],
      ordinal:  { scheme: 'greys' },
      ramp:     { scheme: 'greys' },
    },
    view: { stroke: null },
  };

  /* What a theme without the tokens gets: the engine's light and dark
     palettes, by the scheme the theme declares. */
  var LIGHT_INK = { text: '#1a1a1a', muted: '#555555', border: '#cccccc', borderMuted: '#aaaaaa', grid: 0.6 };
  var DARK_INK  = { text: '#d4d0c8', muted: '#8c8881', border: '#333333', borderMuted: '#444444', grid: 0.8 };

  // -------------------------------------------------------------------------
  // Theme detection: the color-scheme the theme in force declares
  // (tokens.css, a site's theme.css), so a site's own themes need no list
  // here; the system's preference only if it declares neither or both.
  // -------------------------------------------------------------------------

  function isDark() {
    var scheme = getComputedStyle(document.documentElement).getPropertyValue('color-scheme');
    var dark = /(^|\s)dark(\s|$)/.test(scheme), light = /(^|\s)light(\s|$)/.test(scheme);
    if (dark !== light) return dark;
    return window.matchMedia('(prefers-color-scheme: dark)').matches;
  }

  /* A computed color as sRGB bytes and alpha, from the two forms that give
     sRGB numbers: rgb() and color(srgb ...). Null for any other. Colors
     outside sRGB are cut to it; a missing channel (none) is 0. */
  function bytes(computed) {
    var m = /^(rgba?|color)\((srgb )?([^)]*)\)$/.exec(computed);
    if (!m || (m[1] === 'color') !== !!m[2]) return null;
    var v = m[3].split(/[\s,\/]+/).filter(Boolean).map(function (n) { return parseFloat(n) || 0; });
    if (v.length < 3) return null;
    return [0, 1, 2].map(function (i) { return m[2] ? v[i] * 255 : v[i]; })
      .concat(v.length > 3 ? v[3] * 255 : 255)
      .map(function (n) { return Math.round(Math.min(255, Math.max(0, n))); });
  }

  /* A token's color as sRGB bytes and alpha, whatever syntax the theme
     wrote it in (oklch(), color-mix(), …): Vega's own color handling reads
     only a few. The probe, an element of the page, resolves currentColor,
     light-dark() and the rest in the root's context, and a mix of the
     color with itself in sRGB has the browser convert it. Not by painting
     a canvas and reading the pixel: a browser that resists fingerprinting
     (LibreWolf, Tor Browser) answers with false ones. A color the browser
     cannot read, or cannot convert, leaves the fallback. */
  function color(css, token, fallback, probe) {
    function computed() { return getComputedStyle(probe).getPropertyValue('background-color'); }
    probe.style.backgroundColor = fallback;
    probe.style.backgroundColor = css.getPropertyValue(token).trim() || fallback;
    var own = computed(), px = bytes(own);
    if (px) return px;
    probe.style.backgroundColor = 'color-mix(in srgb, ' + own + ', ' + own + ')';
    px = bytes(computed());
    if (px) return px;
    probe.style.backgroundColor = fallback;
    return bytes(computed());
  }

  function hex2(v) { return (v < 16 ? '0' : '') + v.toString(16); }

  function colorString(px) {
    return px[3] === 255 ? '#' + hex2(px[0]) + hex2(px[1]) + hex2(px[2])
      : 'rgba(' + px[0] + ', ' + px[1] + ', ' + px[2] + ', ' + (px[3] / 255).toFixed(3) + ')';
  }

  function between(a, b) {
    // Interpolate premultiplied sRGB and alpha, then unpremultiply. A
    // transparent endpoint contributes no hue; opaque colors retain the
    // original arithmetic midpoint.
    var alpha = a[3] + b[3];
    return [0, 1, 2].map(function (i) {
      return alpha ? Math.round((a[i] * a[3] + b[i] * b[3]) / alpha) : 0;
    }).concat(alpha / 2);
  }

  function themeConfig() {
    var css = getComputedStyle(document.documentElement);
    var f = isDark() ? DARK_INK : LIGHT_INK;
    var probe = document.createElement('span');
    probe.hidden = true;
    probe.style.color = 'inherit';
    probe.style.colorScheme = 'inherit';
    document.documentElement.appendChild(probe);
    var values;
    try {
      var muted = color(css, '--text-muted', f.muted, probe);
      var borderMuted = color(css, '--border-muted', f.borderMuted, probe);
      values = {
        '{serif}':        css.getPropertyValue('--font-serif').trim() || 'serif',
        '{sans}':         css.getPropertyValue('--font-sans').trim() || 'sans-serif',
        '{text}':         colorString(color(css, '--text', f.text, probe)),
        '{muted}':        colorString(muted),
        '{border}':       colorString(color(css, '--border', f.border, probe)),
        '{border-muted}': colorString(borderMuted),
        '{between}':      colorString(between(muted, borderMuted)),
        '{grid-opacity}': f.grid
      };
    } finally {
      probe.remove();
    }
    return JSON.parse(JSON.stringify(CONFIG), function (key, value) {
      return typeof value === 'string' && Object.prototype.hasOwnProperty.call(values, value)
        ? values[value] : value;
    });
  }

  // -------------------------------------------------------------------------
  // Rendering
  // -------------------------------------------------------------------------

  function renderOne(container) {
    var spec = container._vegaSpec;
    if (!spec) return;
    // vegaEmbed is asynchronous and mutates the container. Serialize
    // renders, coalescing theme changes while one is still in flight.
    if (container._vegaRendering) {
      container._vegaRedraw = true;
      return;
    }
    container._vegaRendering = true;
    // Always apply site theme; ignore any config baked into the spec.
    var mergedSpec = Object.assign({}, spec, { config: themeConfig() });
    // Release the previous view (its timers and listeners) before the
    // re-render replaces it.
    if (container._vegaResult) container._vegaResult.finalize();
    container._vegaResult = null;
    Promise.resolve().then(function () {
      // Expressions by interpreter, not new Function: the site's CSP
      // refuses eval, and Vega's default compiler drew nothing under it
      // (audit 2026-12-08, J03).
      var options = { actions: false, renderer: 'svg' };
      if (window.vega && window.vega.expressionInterpreter) {
        options.ast = true;
        options.expr = window.vega.expressionInterpreter;
      }
      return vegaEmbed(container, mergedSpec, options);
    })
      .then(function (result) { container._vegaResult = result; })
      .catch(function (err) { console.error('[viz]', err); })
      .then(function () {
        container._vegaRendering = false;
        if (container._vegaRedraw) {
          container._vegaRedraw = false;
          renderOne(container);
        }
      });
  }

  function renderAll() {
    var scripts = document.querySelectorAll('script.vega-spec');
    for (var i = 0; i < scripts.length; i++) {
      var scriptEl  = scripts[i];
      var container = scriptEl.closest('.vega-container');
      if (!container) continue;
      try {
        // Store the parsed spec on the container before vegaEmbed replaces
        // the container's innerHTML (which removes the <script> element).
        container._vegaSpec = JSON.parse(scriptEl.textContent);
      } catch (e) {
        console.error('[viz] Failed to parse Vega-Lite spec:', e);
        continue;
      }
      renderOne(container);
    }
  }

  function reRenderAll() {
    var containers = document.querySelectorAll('.vega-container');
    for (var i = 0; i < containers.length; i++) {
      renderOne(containers[i]);
    }
  }

  // -------------------------------------------------------------------------
  // Initialisation and theme-change listener
  // -------------------------------------------------------------------------

  document.addEventListener('DOMContentLoaded', renderAll);

  new MutationObserver(function (mutations) {
    for (var i = 0; i < mutations.length; i++) {
      // A season's dressing sets its own ink, as a theme does.
      if (mutations[i].attributeName === 'data-theme'
          || mutations[i].attributeName === 'data-season') {
        reRenderAll();
        return;
      }
    }
  }).observe(document.documentElement, { attributes: true });

  // With no theme chosen, isDark() follows the system; follow its changes too.
  window.matchMedia('(prefers-color-scheme: dark)').addEventListener('change', function () {
    if (!document.documentElement.dataset.theme) reRenderAll();
  });

}());
