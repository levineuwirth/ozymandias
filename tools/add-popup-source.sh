#!/usr/bin/env bash
# add-popup-source.sh — Scaffold a new popup provider end-to-end.
#
# Prompts for the handful of facts unique to a new source (name, label,
# a sample URL), then:
#   1. Probes the upstream for CORS support and content-type.
#   2. Prints a PROVIDERS entry stub you paste into static/js/popups.js.
#   3. If CORS-broken, prints + (on confirmation) appends an nginx
#      location block to nginx/popup-proxy.conf.
#   4. Prints a remaining-steps checklist (icon SVG, CSS, CSP comment).
#
# The parse() body is left as a TODO — writing it requires eyes on the
# actual API response, which this tool also fetches and pretty-prints so
# you can inspect the response shape without a second terminal.
#
# Never writes to static/js/popups.js automatically — that file has too
# much surrounding structure to edit blindly. Copy-paste is safer.

set -euo pipefail

# shellcheck source=tools/site-paths.sh
source "$(dirname "$0")/site-paths.sh"
NGINX_CONF="$SITE_ROOT/nginx/popup-proxy.conf"

# ── helpers ──────────────────────────────────────────────────────────

bold()   { printf '\033[1m%s\033[0m\n' "$*"; }
dim()    { printf '\033[2m%s\033[0m\n' "$*"; }
warn()   { printf '\033[33m%s\033[0m\n' "$*" >&2; }
prompt() { local v; read -r -p "$1 " v; printf '%s' "$v"; }

usage() {
    cat <<EOF
Usage: tools/add-popup-source.sh [--help]

Interactive scaffold for a new popups.js provider. Asks a few
questions, probes the upstream, and prints the code you paste into
the provider table (and, if needed, an nginx reverse-proxy block).

Requires: curl, jq (for JSON pretty-printing), xmllint (optional).
EOF
}

[[ "${1:-}" == "--help" || "${1:-}" == "-h" ]] && { usage; exit 0; }

# The site, for the probe's Origin and the proxy's User-Agent.
ORIGIN="$(site_config url)"
HOST="$(site_config host)"
CONTACT="$(site_config contact-email)"

# ── interactive prompts ──────────────────────────────────────────────

bold "── new popup provider ──"
NAME=$(prompt  "slug (lowercase, used as class + data-popup-source key, e.g. 'zenodo'):")
[[ -z "$NAME" ]] && { warn "slug required"; exit 1; }
# The slug is interpolated into nginx directives (location /proxy/$NAME/,
# set \$upstream_$NAME) — validate like import-photo.sh does so a space,
# ';', or '{' can't produce a config that fails to load.
[[ "$NAME" =~ ^[a-z0-9-]+$ ]] || { warn "slug must match ^[a-z0-9-]+\$"; exit 1; }

LABEL=$(prompt "display label (e.g. 'Zenodo'):")
[[ -z "$LABEL" ]] && LABEL="$NAME"

SAMPLE_URL=$(prompt "sample link URL (the kind readers will click):")
[[ -z "$SAMPLE_URL" ]] && { warn "sample URL required"; exit 1; }

API_URL=$(prompt "sample API URL (leave blank if you haven't found it yet):")

# ── CORS + content-type probe ────────────────────────────────────────

echo
bold "── probing upstream ──"

if [[ -n "$API_URL" ]]; then
    HEADERS=$(curl -sSI -H "Origin: $ORIGIN" "$API_URL" 2>&1 || true)
    # grep returns 1 when no match — tolerate that under `set -e` + pipefail.
    CORS=$(printf '%s\n' "$HEADERS" | grep -i 'access-control-allow-origin' | head -1 | tr -d '\r' || true)
    CT=$(printf   '%s\n' "$HEADERS" | grep -i '^content-type'                | head -1 | tr -d '\r' | awk '{print tolower($2)}' || true)

    if [[ -n "$CORS" ]]; then
        echo "  CORS       ✓  $CORS"
        NEEDS_PROXY=0
    else
        warn "  CORS       ✗  none — upstream needs a reverse proxy"
        NEEDS_PROXY=1
    fi

    echo "  Content-Type: ${CT:-unknown}"
    case "$CT" in
        *xml*|*atom*) FETCH_TYPE=xml ;;
        *json*)       FETCH_TYPE=json ;;
        *)            FETCH_TYPE=json; warn "  (unrecognized type — defaulting to json)" ;;
    esac
    echo "  fetchType  → $FETCH_TYPE"
else
    warn "  no API URL supplied; assuming json + CORS-OK (edit by hand if wrong)"
    FETCH_TYPE=json
    NEEDS_PROXY=0
fi

# ── sample response dump (helps write the parser) ────────────────────

if [[ -n "$API_URL" ]]; then
    echo
    bold "── sample response (first ~40 lines) ──"
    RAW=$(curl -sS "$API_URL" 2>&1 || true)
    if [[ "$FETCH_TYPE" == json ]] && command -v jq >/dev/null; then
        printf '%s\n' "$RAW" | jq -C . 2>/dev/null | head -40 || printf '%s\n' "$RAW" | head -40
    elif [[ "$FETCH_TYPE" == xml ]] && command -v xmllint >/dev/null; then
        printf '%s\n' "$RAW" | xmllint --format - 2>/dev/null | head -40 || printf '%s\n' "$RAW" | head -40
    else
        printf '%s\n' "$RAW" | head -40
    fi
fi

# ── proxy prefix + upstream host derivation ──────────────────────────

# UPSTREAM_HOST is derived unconditionally: the no-proxy (direct CORS
# fetch) case is exactly when the host must be added to connect-src, so
# the checklist's CSP reminder below needs it populated either way.
UPSTREAM_HOST=$(printf '%s' "$API_URL" | awk -F/ '{print $3}')
# It goes into an nginx `set`, proxy_ssl_name and the CSP: a bare DNS
# name only, so no user@, :port, space or ';' reaches either; and a URL
# without its scheme, which leaves it empty, is refused too.
if [[ -n "$API_URL" && ! "$UPSTREAM_HOST" =~ ^[A-Za-z0-9]([A-Za-z0-9-]*[A-Za-z0-9])?(\.[A-Za-z0-9]([A-Za-z0-9-]*[A-Za-z0-9])?)+$ ]]; then
    warn "upstream host '$UPSTREAM_HOST' is not a plain host name (no user@, :port or path)"
    exit 1
fi
if [[ "$NEEDS_PROXY" -eq 1 ]]; then
    UPSTREAM_PATH=$(printf '%s' "$API_URL" | awk -F/ 'BEGIN{OFS="/"} {$1=""; $2=""; $3=""; print}' | sed 's|^///||')
    UPSTREAM_PATH="${UPSTREAM_PATH%%\?*}"
    UPSTREAM_ARGS=""
    [[ "$API_URL" == *"?"* ]] && UPSTREAM_ARGS="${API_URL#*\?}"
    PROXY_PATH="/proxy/$NAME/"
    PROXY_API_URL="$PROXY_PATH$UPSTREAM_PATH"
    [[ -n "$UPSTREAM_ARGS" ]] && PROXY_API_URL="$PROXY_API_URL?$UPSTREAM_ARGS"
else
    PROXY_API_URL="$API_URL"
fi

# ── PROVIDERS entry stub ─────────────────────────────────────────────

# The host readers' links have, as a pattern for the whole host name with
# its dots escaped. Every PROVIDERS entry has one, and getProvider asks it
# of each listed entry before `match`: a stub without it threw a TypeError
# for every link no earlier entry claimed (audit 2026-12-24, P1-1).
SAMPLE_HOST=$(printf '%s' "$SAMPLE_URL" | awk -F/ '{print tolower($3)}' | sed 's/:[0-9]*$//')
if printf '%s' "$SAMPLE_HOST" | grep -Eq '^[a-z0-9]([a-z0-9.-]*[a-z0-9])?$'; then
    BARE_HOST=$(printf '%s' "${SAMPLE_HOST#www.}" | sed 's/\./\\./g')
    case "$SAMPLE_HOST" in
        www.*) HOST_PATTERN="/^(?:www\\.)?$BARE_HOST\$/" ;;
        *)     HOST_PATTERN="/^$BARE_HOST\$/" ;;
    esac
else
    HOST_PATTERN='/^TODO-host-of-the-public-URL$/'
fi

echo
bold "── paste into the engine's static/js/popups.js (PROVIDERS array) ──"
dim   "   Insertion order = match priority; pick a spot before less-specific entries."
echo
cat <<EOF
        /* $LABEL — TODO: one-line description. */
        {
            name: '$NAME', label: '$LABEL',
            host:  $HOST_PATTERN,
            match: /TODO-regex-for-public-URL/,
            fetchType: '$FETCH_TYPE',
            url: function (ctx) {
                return '${PROXY_API_URL:-TODO-upstream-URL}'; // uses ctx.match / ctx.href
            },
            parse: function (data) {
                // TODO: map response to { title, authors?, meta?, abstract?, stats? }
                if (!data || !data.TITLE_FIELD) return null;
                return {
                    title:    data.TITLE_FIELD,
                    authors:  data.AUTHORS_FIELD || [],
                    abstract: data.ABSTRACT_FIELD || ''
                };
            }
        },
EOF

# ── nginx proxy block ────────────────────────────────────────────────

# A shape guard from the sample: literal characters escaped, each run of
# digits (an id, mostly) widened to \d{1,20}. A sample with anything
# outside the safe set gets a guard that matches nothing, to be written
# by hand. Either way it is a first draft of the allow-list the other
# proxies keep (see the head of popup-proxy.conf), not a finished one.
shape() {  # TEXT ALLOWED-CHARS-REGEX
    if [[ -z "$1" || ! "$1" =~ ^[$2]+$ ]]; then printf 'TODO-write-this-shape'; return; fi
    printf '%s' "$1" | sed -e 's/[.[\*^$()+?{}|\\]/\\&/g' -e 's/[0-9][0-9]*/\\d{1,20}/g'
}

if [[ "$NEEDS_PROXY" -eq 1 ]]; then
    VAR="upstream_${NAME//-/_}"
    PATH_SHAPE="$(shape "$UPSTREAM_PATH" 'A-Za-z0-9._~/%-')"
    if [[ -n "$UPSTREAM_ARGS" ]]; then
        ARGS_GUARD="    if (\$args !~ \"^$(shape "$UPSTREAM_ARGS" 'A-Za-z0-9._~%=&+-')\$\") { return 404; }"
    else
        ARGS_GUARD="    if (\$args) { return 404; }"
    fi
    echo
    bold "── nginx block for $NGINX_CONF ──"
    dim   "   Modeled on the PubMed block there: check the shape guards against what popups.js sends."
    NGINX_BLOCK=$(cat <<EOF

# ── $LABEL ───────────────────────────────────────────────────────────
# TODO: the upstream, why it needs a proxy, and where popups.js builds
# the URL (file:line), as the blocks above have.
location ^~ /proxy/$NAME/ {
    if (\$request_method !~ "^(?:GET|HEAD)\$") { return 404; }

    # Only the shape popups.js sends; anything else is refused, so the
    # upstream's other pages are not served under this origin (S03).
    if (\$uri !~ "^/proxy/$NAME/$PATH_SHAPE\$") { return 404; }
$ARGS_GUARD

    set \$$VAR $UPSTREAM_HOST;
    # Prefix-strip explicitly: a URI part on a variable proxy_pass
    # replaces the whole request URI (see the arXiv Atom block).
    rewrite ^/proxy/$NAME/(.*)\$ /\$1 break;
    proxy_pass https://\$$VAR;
    proxy_set_header Host \$$VAR;
    proxy_set_header User-Agent "$HOST popup-proxy ($CONTACT)";

    proxy_ssl_server_name        on;
    proxy_ssl_name               \$$VAR;
    proxy_ssl_verify             on;
    proxy_ssl_trusted_certificate /etc/ssl/certs/ca-certificates.crt;
    proxy_ssl_verify_depth       2;

    proxy_set_header Cookie        "";
    proxy_set_header Authorization "";
    proxy_hide_header Set-Cookie;
    proxy_ignore_headers Set-Cookie;

    proxy_hide_header Strict-Transport-Security;
    proxy_hide_header Content-Security-Policy;
    proxy_hide_header X-Frame-Options;
    proxy_hide_header X-Robots-Tag;
    proxy_hide_header Access-Control-Allow-Origin;
    include snippets/security-headers.conf;
    include snippets/security-framing.conf;
    # Data for fetch(), never a document: opened directly, it is inert.
    add_header Content-Security-Policy "sandbox; default-src 'none'" always;
    add_header X-Robots-Tag "noindex, nofollow" always;

    proxy_cache popup_proxy;
    proxy_cache_valid 200 30d;
    proxy_cache_valid any  5m;
    proxy_cache_use_stale error timeout updating http_500 http_502 http_503 http_504;
    proxy_cache_lock on;
    add_header X-Cache-Status \$upstream_cache_status always;

    add_header Access-Control-Allow-Origin "\$scheme://\$host" always;
}
EOF
)
    printf '%s\n' "$NGINX_BLOCK"

    echo
    ANSWER=$(prompt "append this block to nginx/popup-proxy.conf now? [y/N]")
    if [[ "$ANSWER" =~ ^[Yy] ]]; then
        printf '%s\n' "$NGINX_BLOCK" >> "$NGINX_CONF"
        echo "  appended to $NGINX_CONF"
    else
        echo "  skipped — paste manually when ready"
    fi
fi

# ── remaining-steps checklist ────────────────────────────────────────

echo
bold "── remaining manual steps ──"
dim   "   Steps 1 to 5 are in the engine (engine/ from the site); 6 is the site's."
cat <<EOF
  1. In static/js/popups.js: paste the PROVIDERS entry into the table
     (it lives after the provider helpers; order = match priority),
     check its host pattern, and fill the TODO regex + parse() body.

  2. In switches.yaml: add $NAME to popups' \`providers:\` list. The
     build refuses a site that lists a provider the engine does not.

  3. In static/css/popups.css: add an icon rule (copy any existing
     .popup-source[data-popup-source="…"]::before block and swap in the
     $NAME key + the mask-image path).

  4. Add static/images/link-icons/$NAME.svg — used by both the inline
     link icon and the popup source label. Monochrome SVG, currentColor.

  5. In build/Filters/Links.hs: add a clause to \`iconForHost\` so links
     to this source get data-link-icon="$NAME" at build time.

  6. In the site's site.yaml: add $NAME to \`popup-providers:\`. An
     entry the site does not list is never asked.
EOF

if [[ "$NEEDS_PROXY" -eq 0 && -n "$UPSTREAM_HOST" ]]; then
    echo "  7. Add https://$UPSTREAM_HOST to connect-src in"
    echo "     nginx/security-headers.conf (direct CORS fetches are blocked"
    echo "     by CSP otherwise), and mirror it in the popups.js top-comment."
fi

echo
dim "done."
