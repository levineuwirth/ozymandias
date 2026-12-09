/* math.js — on pages with math: a display formula too wide for its column
   can be scrolled from the keyboard.

   The math itself needs no script. The generator writes it as MathML
   (build/Filters/Math.hs), which the browser draws in the site's math face,
   each formula in a <span class="math inline"> or <span class="math
   display">; a display formula's wrapper scrolls what is too wide
   (typography.css). A scroller the keyboard cannot reach can only be
   scrolled with a pointer (WCAG 2.1.1), so the ones that overflow, and only
   those, take a tab stop: one for every equation was the flood audit J04
   removed. Rechecked as their width changes, when the math face arrives,
   and for math a transclusion brings (`ozy:content-added`; utils.js loads
   this file then on a page that had none).

   An inline formula wider than its line cannot wrap, and ran off the
   page, or under a collapsed section's overflow, out of sight (audit
   2026-12-08, X3). Those, and only those, become scrollers like the
   display ones (.math-wide, typography.css): every inline formula a
   scroller would sit each one on its bottom edge, off the baseline. */
(function () {
    'use strict';

    if (window.ozyMath) return;
    window.ozyMath = true;

    function markScroller(el) {
        if (el.scrollWidth > el.clientWidth + 1) {
            el.setAttribute('tabindex', '0');
            /* A group, not a region: a page has several, and landmarks
               must each have a name of their own. */
            el.setAttribute('role', 'group');
            el.setAttribute('aria-label', 'Equation, scrolls sideways');
        } else if (el.getAttribute('role') === 'group') {
            el.removeAttribute('tabindex');
            el.removeAttribute('role');
            el.removeAttribute('aria-label');
        }
    }

    var scrollers = window.ResizeObserver ? new ResizeObserver(function (entries) {
        entries.forEach(function (e) {
            if (e.target.matches('.math.display')) markScroller(e.target);
            else (lines.get(e.target) || []).forEach(markWide);   /* a Set */
        });
    }) : null;

    /* The block an inline formula sets in, and the width it has there. */
    function lineOf(el) {
        var b = el.parentElement;
        while (b && b !== document.body && getComputedStyle(b).display.indexOf('inline') === 0) {
            b = b.parentElement;
        }
        return b || document.body;
    }

    function room(block) {
        var cs = getComputedStyle(block);
        return block.clientWidth - (parseFloat(cs.paddingLeft) || 0) - (parseFloat(cs.paddingRight) || 0);
    }

    /* Its own width is the <math>'s, which keeps its size inside the
       scroller, so marking never changes the answer. */
    function markWide(el) {
        var math = el.querySelector('math');
        if (!math) return;
        /* Not drawn (a hidden backlink preview, a closed section): no room
           to measure, and nothing to scroll. */
        var width = math.getBoundingClientRect().width;
        var wide = width > 0 && width > room(lineOf(el)) + 1;
        if (wide && !el.classList.contains('math-wide')) {
            el.classList.add('math-wide');
            el.setAttribute('tabindex', '0');
            el.setAttribute('role', 'group');
            el.setAttribute('aria-label', 'Formula, scrolls sideways');
        } else if (!wide && el.classList.contains('math-wide')) {
            el.classList.remove('math-wide');
            el.removeAttribute('tabindex');
            el.removeAttribute('role');
            el.removeAttribute('aria-label');
        }
    }

    /* block -> the Set of its inline formulas: a Set, so a container
       announced twice (ozy:content-added) lists each formula once. */
    var lines = window.Map && window.Set ? new Map() : null;

    function inlines(scope) {
        var root = scope && scope.querySelectorAll ? scope : document;
        var found = Array.prototype.slice.call(root.querySelectorAll('.math.inline'));
        if (root.nodeType === 1 && root.matches('.math.inline')) found.unshift(root);
        return found;
    }

    function displays(scope) {
        var root = scope && scope.querySelectorAll ? scope : document;
        var found = Array.prototype.slice.call(root.querySelectorAll('.math.display'));
        if (root.nodeType === 1 && root.matches('.math.display')) found.unshift(root);
        return found;
    }

    function watch(scope) {
        displays(scope).forEach(function (el) {
            markScroller(el);
            if (scrollers) scrollers.observe(el);
        });
        inlines(scope).forEach(function (el) {
            markWide(el);
            if (scrollers && lines) {
                var block = lineOf(el);
                if (!lines.has(block)) { lines.set(block, new Set()); scrollers.observe(block); }
                lines.get(block).add(el);
            }
        });
    }

    /* A formula widens without its box changing size when the math face
       arrives, which the observer does not see: look again then. */
    function recheck() {
        displays(document).forEach(markScroller);
        inlines(document).forEach(markWide);
    }
    if (document.fonts && document.fonts.ready) document.fonts.ready.then(recheck);
    window.addEventListener('load', recheck);

    if (document.readyState === 'loading') {
        document.addEventListener('DOMContentLoaded', function () { watch(document); });
    } else {
        watch(document);
    }

    document.addEventListener('ozy:content-added', function (e) {
        watch(e.detail && e.detail.container);
    });
})();
