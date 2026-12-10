#!/usr/bin/env bash
# preset-signing-passphrase.sh — Cache the signing key's passphrase so that
# automated builds can sign without a prompt.
#
# Run this ONCE in an interactive terminal after system boot (or after the
# cache expires). The passphrase is cached for 24 h.
#
#   gpg: in the dedicated signing agent (see gpg-agent.conf), by keygrip.
#   sq:  sq has no agent cache, so in a file only you can read, in the
#        per-user runtime directory, which is RAM and is cleared at reboot
#        (tools/signing.sh). sign-site.sh refuses it after 24 h. The
#        passphrase is checked by a test signature before it is kept.
#
# Usage:
#   engine/tools/preset-signing-passphrase.sh
#
# The script will prompt for the passphrase via the terminal (not pinentry).

set -euo pipefail

# shellcheck source=tools/site-paths.sh
source "$(dirname "$0")/site-paths.sh"
# shellcheck source=tools/signing.sh
source "$(dirname "$0")/signing.sh"

if [ -z "$SIGNING_KEY" ]; then
    echo "Error: no signing key; site.yaml has no signing-fingerprint." >&2
    exit 1
fi

# IFS= keeps the passphrase's leading and trailing blanks, which read strips
# by default: a passphrase with them was refused by sq, and gpg cached the
# stripped one without a word (audit 2026-12-08, D07).
read_passphrase() {
    echo -n "Signing key passphrase: "
    IFS= read -rs PASSPHRASE
    echo
}

# The test signature's output, removed however the script ends.
check=""
tmp=""
trap 'rm -f -- ${tmp:+"$tmp"} ${check:+"$check"}' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

if [ "$SIGNING_TOOL" = sq ]; then
    if ! CACHE="$(signing_cache_file)"; then
        echo "Error: no per-user runtime directory (XDG_RUNTIME_DIR) to keep the passphrase in" >&2
        exit 1
    fi
    if ! sq --home "$SQ_SIGNING_HOME" --batch cert list --cert "$SIGNING_KEY" >/dev/null 2>&1; then
        echo "Error: no certificate $SIGNING_KEY in $SQ_SIGNING_HOME" >&2
        exit 1
    fi
    read_passphrase
    # umask before anything is created: the directory and the file are
    # never readable by anyone else, not even for a moment.
    umask 077
    mkdir -p "$(dirname "$CACHE")"
    tmp="$CACHE.tmp.$$"
    # printf, not `echo -n`: a passphrase starting with -e/-n/-E would be
    # eaten as an echo option. No newline: sq reads the file as the password.
    printf '%s' "$PASSPHRASE" > "$tmp"
    unset PASSPHRASE
    check="$(mktemp)"
    if ! SIGNING_PASSWORD_FILE="$tmp" sign_detached /dev/null "$check" >/dev/null 2>&1; then
        rm -f "$check"
        echo "Error: that passphrase does not unlock $SIGNING_KEY in $SQ_SIGNING_HOME; nothing cached" >&2
        exit 1
    fi
    rm -f "$check"
    mv -f "$tmp" "$CACHE"
    echo "Passphrase cached for $SIGNING_KEY in $CACHE (24 h TTL)."
    exit 0
fi

# Where gpg keeps its helpers: gpgconf knows (/usr/lib/gnupg on Debian,
# Ubuntu and Arch; a store path on NixOS), else the usual place.
GPG_PRESET="$(gpgconf --list-dirs libexecdir 2>/dev/null)/gpg-preset-passphrase"
[ -x "$GPG_PRESET" ] || GPG_PRESET="/usr/lib/gnupg/gpg-preset-passphrase"

# The agent caches by keygrip: the signing subkey's, found from the
# fingerprint site.yaml records (signing-fingerprint).
FINGERPRINT="$SIGNING_KEY"
KEYGRIP="$(gpg --homedir "$GNUPGHOME" --batch --with-colons --with-keygrip --list-keys "$FINGERPRINT" 2>/dev/null \
    | awk -F: -v fpr="$FINGERPRINT" '$1 == "fpr" { hit = ($10 == fpr) } $1 == "grp" && hit { print $10; exit }' \
    || true)"
if [ -z "$KEYGRIP" ]; then
    echo "Error: no key ${FINGERPRINT:-(no signing-fingerprint)} in $GNUPGHOME" >&2
    exit 1
fi

if [ ! -x "$GPG_PRESET" ]; then
    echo "Error: gpg-preset-passphrase not found at $GPG_PRESET" >&2
    exit 1
fi

# Every gpg program below reads the agent's home from it, as well as from
# --homedir.
export GNUPGHOME

# Ensure the agent is running with our config.
gpg-connect-agent --homedir "$GNUPGHOME" /bye >/dev/null 2>&1 || true

read_passphrase

# printf, not `echo -n`: a passphrase starting with -e/-n/-E would be
# eaten as an echo option.
printf '%s' "$PASSPHRASE" | "$GPG_PRESET" --homedir "$GNUPGHOME" --preset "$KEYGRIP"
unset PASSPHRASE

# The agent takes any string: a test signature, as sign-site.sh's pre-flight
# makes, says whether it unlocks the key, and a wrong one is not left cached
# (D07).
check="$(mktemp)"
if ! sign_detached /dev/null "$check" >/dev/null 2>&1; then
    "$GPG_PRESET" --homedir "$GNUPGHOME" --forget "$KEYGRIP" || true
    echo "Error: that passphrase does not unlock $FINGERPRINT in $GNUPGHOME; nothing cached" >&2
    exit 1
fi

echo "Passphrase cached for keygrip $KEYGRIP (24 h TTL); a test signature succeeded."
