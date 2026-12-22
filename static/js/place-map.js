/* Place maps — a Leaflet map of places, for any page (the maps switch).
 *
 * Loaded where a page's context has `place-map` (a page's front matter,
 * `place-map: true`, or the photography map page), through the gating in
 * templates/partials/head.html and templates/default.html.
 *
 * A page asks for a map with an element naming its data:
 *
 *     <div class="place-map" data-place-map="/places.json"
 *          role="region" aria-label="Map of ..."></div>
 *
 * and every such element is drawn once the page has loaded. The data is a
 * JSON array of pins, each {lat, lon, title, url, location, meta}: lat and
 * lon numbers, the rest strings, all but lat and lon optional. A pin with no
 * number for lat or lon is left off. `data-place-map-empty` is the sentence
 * shown when there are no pins. `data-place-map-only`, a pin's url, draws the
 * pins that have it and no others, unlinked: a place's map on its own page.
 * `data-place-map-zoom` is the zoom a lone place is shown at (9).
 *
 * window.ozyPlaceMap.draw(container, options) draws one map by hand (the
 * photography map is drawn so, with its own labels, tooltips and targets):
 *   src       the data's URL;
 *   prefix    the class names' stem (place-map): the container's state
 *             classes PREFIX--empty and PREFIX--error, the pin PREFIX-pin,
 *             the tooltip's wrapper PREFIX-tooltip-wrap;
 *   noun      what a pin is, plural, for a place's title (places);
 *   empty     the sentence (HTML) shown with no pins;
 *   only      the url of the pins to draw, unlinked (all, if none);
 *   zoom      a lone place's zoom (9);
 *   label, tooltip, target
 *             given a place {lat, lon, pins, label}: its name, its
 *             tooltip's HTML (or null for none), and the URL a click goes
 *             to (or null for none);
 *   hooks     a site's own, {marker, tooltip, target, ready}, over these.
 *
 * Tile source: OpenStreetMap's own tiles, which need no key. Their usage
 * policy asks for the attribution wired in below and for a Referer, so a
 * site's Referrer-Policy must send at least its origin. They are drawn in
 * gray by modules/leaflet.css.
 */
(function () {
    'use strict';

    var TILE_URL      = 'https://tile.openstreetmap.org/{z}/{x}/{y}.png';
    var TILE_ATTRIB   = '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors';
    var FALLBACK_VIEW = [20, 0];   // [lat, lon] when there are zero pins
    var FALLBACK_ZOOM = 2;

    // Leaflet resolves its default marker images from the URL of leaflet.js;
    // the vendored copy keeps them under /leaflet/images/.
    function configureMarkerIconPaths() {
        if (typeof L === 'undefined' || !L.Icon || !L.Icon.Default) return;
        L.Icon.Default.mergeOptions({
            iconRetinaUrl: '/leaflet/images/marker-icon-2x.png',
            iconUrl:       '/leaflet/images/marker-icon.png',
            shadowUrl:     '/leaflet/images/marker-shadow.png'
        });
    }

    function escapeHtml(s) {
        return String(s)
            .replace(/&/g, '&amp;')
            .replace(/</g, '&lt;')
            .replace(/>/g, '&gt;')
            .replace(/"/g, '&quot;')
            .replace(/'/g, '&#39;');
    }

    // ------------------------------------------------------------------
    // The defaults: a pin is a place of its own, named by its title.
    // ------------------------------------------------------------------

    // Pins at one exact position are one place; it is named by every
    // distinct title there.
    function defaultLabel(group) {
        var seen = [];
        group.pins.forEach(function (p) {
            if (p.title && seen.indexOf(p.title) === -1) seen.push(p.title);
        });
        return seen.length ? seen.join(' · ') : 'Untitled';
    }

    function defaultTarget(group) {
        return group.pins.length === 1 ? (group.pins[0].url || null) : null;
    }

    function defaultTooltip(prefix, noun) {
        return function (group) {
            var lines = [];
            if (group.pins.length === 1) {
                var pin = group.pins[0];
                if (pin.meta)     lines.push(pin.meta);
                if (pin.location) lines.push(pin.location);
            } else {
                lines.push(group.pins.length + ' ' + noun);
            }
            return '<div class="' + prefix + '-tooltip">'
                 + '<div class="' + prefix + '-tooltip-title">' + escapeHtml(group.label) + '</div>'
                 + lines.map(function (l) {
                       return '<div class="' + prefix + '-tooltip-meta">' + escapeHtml(l) + '</div>';
                   }).join('')
                 + '</div>';
        };
    }

    function renderState(container, prefix, state, html) {
        container.classList.add(prefix + '--' + state);
        container.innerHTML = '<p class="' + prefix + '-' + state + '">' + html + '</p>';
    }

    // ------------------------------------------------------------------
    // Drawing
    // ------------------------------------------------------------------

    function draw(container, options) {
        var o       = options || {};
        var prefix  = o.prefix || 'place-map';
        var noun    = o.noun || 'places';
        var hooks   = o.hooks || {};
        var label   = o.label || defaultLabel;
        var tooltip = o.tooltip || defaultTooltip(prefix, noun);
        var target  = o.target || defaultTarget;
        var empty   = o.empty || 'Nothing to show on the map yet.';

        // Leaflet must be present: the page's scripts load it before this
        // file, but a failed fetch of it should say so, not throw.
        if (typeof L === 'undefined') {
            renderState(container, prefix, 'error', 'Map library failed to load.');
            return;
        }
        configureMarkerIconPaths();

        /* Under the normal cache rules: `force-cache` used any stored copy
           however old, so a returning visitor need not see a pin added
           since (audit J11). */
        fetch(o.src)
            .then(function (r) {
                if (!r.ok) throw new Error('HTTP ' + r.status);
                return r.json();
            })
            .then(function (pins) {
                if (o.only && Array.isArray(pins)) {
                    pins = pins.filter(function (p) { return p.url === o.only; });
                }
                if (!Array.isArray(pins) || pins.length === 0) {
                    renderState(container, prefix, 'empty', empty);
                    return;
                }

                var map = L.map(container, {
                    scrollWheelZoom: false,        // require explicit interaction
                    zoomControl: true,
                    attributionControl: true
                }).setView(FALLBACK_VIEW, FALLBACK_ZOOM);

                L.tileLayer(TILE_URL, {
                    attribution: TILE_ATTRIB,
                    maxZoom:     19
                }).addTo(map);

                // One marker per PLACE, not per pin.
                //
                // Pins sharing a position exactly (a city-precision
                // photograph, two entries at one address) are one place.
                // Adding them as separate markers gave markercluster nothing
                // to separate: a click spiderfied identical points into a
                // starburst around one spot, a drawing of the clustering
                // rather than of anywhere. Aggregating first says what the
                // data says: one place, with a count.
                var groups = {};
                pins.forEach(function (pin) {
                    if (typeof pin.lat !== 'number' || typeof pin.lon !== 'number') return;
                    var key = pin.lat + ',' + pin.lon;
                    if (!groups[key]) {
                        groups[key] = { lat: pin.lat, lon: pin.lon, pins: [] };
                    }
                    groups[key].pins.push(pin);
                });
                Object.keys(groups).forEach(function (key) {
                    groups[key].label = label(groups[key]);
                });

                var hasCluster = typeof L.markerClusterGroup === 'function';
                var layer = hasCluster ? L.markerClusterGroup() : L.featureGroup();
                var placed = 0;

                Object.keys(groups).forEach(function (key) {
                    var g     = groups[key];
                    var count = g.pins.length;

                    // A div icon, not the default PNG: it scales with the
                    // count, carries the number, and leaves the map no
                    // bitmap that has to resolve.
                    var pin = {
                        className: prefix + '-pin',
                        html:      count > 1 ? '<span>' + count + '</span>' : '<span></span>',
                        size:      count > 1 ? 34 : 22,
                        title:     g.label + (count > 1 ? ' — ' + count + ' ' + noun : '')
                    };
                    // marker(place): {className, html, size, title}, any of them.
                    var own = hooks.marker ? hooks.marker(g) : null;
                    if (own) Object.keys(own).forEach(function (k) { pin[k] = own[k]; });
                    var marker = L.marker([g.lat, g.lon], {
                        icon: L.divIcon({
                            className:  pin.className,
                            html:       pin.html,
                            iconSize:   [pin.size, pin.size],
                            iconAnchor: [pin.size / 2, pin.size / 2]
                        }),
                        title: pin.title
                    });

                    // tooltip(place): its HTML, or null for none.
                    var tip = hooks.tooltip ? hooks.tooltip(g) : tooltip(g);
                    if (tip) {
                        marker.bindTooltip(tip, {
                            direction: 'top',
                            offset:    [0, -18],
                            className: prefix + '-tooltip-wrap',
                            opacity:   1
                        });
                    }

                    // target(place): a URL, or null for none.
                    var to = hooks.target ? hooks.target(g) : o.only ? null : target(g);
                    if (to) {
                        marker.on('click', function () { window.location.href = to; });
                    }

                    layer.addLayer(marker);
                    placed += 1;
                });

                map.addLayer(layer);

                // Frame the pins, half a cluster's bubble clear of the edge
                // (in pixels: a share of the bounds cost a phone a whole
                // zoom level); a lone place gets a moderate zoom rather than
                // the whole world around it.
                if (placed === 1) {
                    var only = groups[Object.keys(groups)[0]];
                    map.setView([only.lat, only.lon], o.zoom || 9);
                } else {
                    var bounds = layer.getBounds();
                    if (bounds.isValid()) {
                        map.fitBounds(bounds, { padding: [20, 20] });
                    }
                }

                // Wheel zoom only while the map has focus, so a reader
                // scrolling past is not caught by it. Every focus, not the
                // first only: after one blur it never came back (audit J11).
                map.on('focus', function () { map.scrollWheelZoom.enable(); });
                map.on('blur',  function () { map.scrollWheelZoom.disable(); });

                // ready(map, layer, places): the drawn map, for a site's own
                // layers or controls.
                if (hooks.ready) {
                    hooks.ready(map, layer, Object.keys(groups).map(function (k) { return groups[k]; }));
                }
            })
            .catch(function (err) {
                renderState(container, prefix, 'error',
                            escapeHtml('Could not load map data: ' + err.message));
            });
    }

    window.ozyPlaceMap = { draw: draw };

    document.addEventListener('DOMContentLoaded', function () {
        var maps = document.querySelectorAll('[data-place-map]');
        Array.prototype.forEach.call(maps, function (el) {
            var empty = el.getAttribute('data-place-map-empty');
            draw(el, {
                src:   el.getAttribute('data-place-map'),
                only:  el.getAttribute('data-place-map-only'),
                zoom:  Number(el.getAttribute('data-place-map-zoom')) || null,
                empty: empty ? escapeHtml(empty) : null
            });
        });
    });
}());
