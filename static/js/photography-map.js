/* Photography section — the map of photographs.
 *
 * Loaded only on /photography/map/ via the photography-map context flag
 * gating in templates/default.html, after place-map.js (the maps switch,
 * which photography needs), which draws it: tiles, clustering, the pins
 * and the page's scroll behavior are that file's. What is the
 * photographs' is here: a place's name, tooltip and click target.
 *
 * Pin source: /photography/map.json — emitted by the Hakyll
 * photographyMapDataRule, with city-precision (or per-photo override)
 * coordinate rounding applied at build time. Full-precision coords
 * never reach the client.
 *
 * Marker behavior:
 *   * Click: navigate to the photo entry page, or the series all of a
 *     place's photographs share.
 *   * Hover: tooltip with thumbnail + title + captured date.
 *   * Dense areas: leaflet.markercluster groups overlapping pins,
 *     expanding on click.
 *
 * The page chrome (header, toggle, attribution paragraph) renders
 * pre-JS so search engines and no-JS readers see the orientation
 * copy. Only the map viewport itself depends on Leaflet loading.
 */
(function () {
    'use strict';

    var MAP_DATA_URL  = '/photography/map.json';
    var MAP_ELEMENT   = 'photography-map';

    function escapeHtml(s) {
        return String(s)
            .replace(/&/g, '&amp;')
            .replace(/</g, '&lt;')
            .replace(/>/g, '&gt;')
            .replace(/"/g, '&quot;')
            .replace(/'/g, '&#39;');
    }

    // ------------------------------------------------------------------
    // Place-level helpers
    // ------------------------------------------------------------------

    // "Munich, Germany" -> "Munich". The country repeats across every pin in
    // a country-sized view and earns no space in a marker label.
    //
    // A rounded coordinate can hold more than one place — two towns four
    // kilometers apart can land on the same
    // city-precision point — so the label lists every distinct one rather
    // than naming whichever frame happened to come first and quietly
    // mislabelling the rest.
    function placeLabel(group) {
        var seen = [];
        group.pins.forEach(function (p) {
            if (!p.location) return;
            var name = p.location.split(',')[0].trim();
            if (name && seen.indexOf(name) === -1) seen.push(name);
        });
        if (seen.length) return seen.join(' · ');
        return group.pins[0].title || 'Untitled';
    }

    // A click should land somewhere that shows the place. If every frame here
    // belongs to one series, that series is the answer; a lone frame goes to
    // itself; a mixed pile has no single right destination, so it gets none
    // and stays a hover-only marker.
    function groupTarget(group) {
        if (group.pins.length === 1) return group.pins[0].url || null;
        var series = group.pins[0].series;
        if (!series) return null;
        var shared = group.pins.every(function (p) { return p.series === series; });
        return shared ? '/photography/' + series + '/' : null;
    }

    function groupTooltipHtml(group) {
        var count = group.pins.length;
        if (count === 1) return tooltipHtml(group.pins[0]);

        var strip = group.pins.slice(0, 4).map(function (p) {
            /* P01: `thumb` is the .w480 rung where the build found one
               (see buildPin in build/Photography.hs), so the strip's 46px
               squares no longer pull the 2400px delivery source. The
               intrinsic size is declared so a slow thumbnail does not
               reflow the tooltip it is inside. */
            return p.thumb
                ? '<img class="photography-map-strip-img" src="'
                  + escapeHtml(p.thumb) + '" alt="" loading="lazy"'
                  + ' decoding="async" width="46" height="46">'
                : '';
        }).join('');

        var dates = group.pins
            .map(function (p) { return p.captured; })
            .filter(Boolean)
            .sort();
        var when = dates.length
            ? (dates[0] === dates[dates.length - 1]
                ? dates[0]
                : dates[0] + ' – ' + dates[dates.length - 1])
            : '';

        return '<div class="photography-map-tooltip photography-map-tooltip--group">'
             + '<div class="photography-map-strip">' + strip + '</div>'
             + '<div class="photography-map-tooltip-title">' + escapeHtml(placeLabel(group)) + '</div>'
             + '<div class="photography-map-tooltip-meta">' + count + ' photographs'
             + (when ? ' · ' + escapeHtml(when) : '') + '</div>'
             + '</div>';
    }

    function tooltipHtml(pin) {
        /* The tooltip image is 14rem wide (280px) and 8rem tall, cropped
           with object-fit; the .w480 rung the build hands us covers that
           at 2x. Width/height are the CSS box, not the file's intrinsic
           size — object-fit makes them the same claim to the layout. */
        var thumb = pin.thumb
            ? '<img class="photography-map-tooltip-img" src="' + escapeHtml(pin.thumb)
              + '" alt="" loading="lazy" decoding="async"'
              + ' width="280" height="160">'
            : '';
        var date = pin.captured
            ? '<div class="photography-map-tooltip-date">' + escapeHtml(pin.captured) + '</div>'
            : '';
        return ''
            + '<div class="photography-map-tooltip">'
            + thumb
            + '<div class="photography-map-tooltip-title">' + escapeHtml(pin.title || '(untitled)') + '</div>'
            + date
            + '</div>';
    }

    var EMPTY = 'No geo-tagged photographs yet. Photos with a '
              + '<code>geo:</code> frontmatter field will appear here.';

    document.addEventListener('DOMContentLoaded', function () {
        var container = document.getElementById(MAP_ELEMENT);
        if (!container || !window.ozyPlaceMap) return;

        /* A site's own drawing of the map (window.ozyPhotography.registerMap;
           contract.yaml's scripts), registered by now: each hook is given a
           place, {lat, lon, pins, label}, and what it leaves out is the
           engine's. */
        var hooks = (window.ozyPhotography && window.ozyPhotography.mapHooks) || {};

        window.ozyPlaceMap.draw(container, {
            src:     MAP_DATA_URL,
            prefix:  MAP_ELEMENT,
            noun:    'photographs',
            empty:   EMPTY,
            label:   placeLabel,
            tooltip: groupTooltipHtml,
            target:  groupTarget,
            hooks:   hooks
        });
    });

}());
