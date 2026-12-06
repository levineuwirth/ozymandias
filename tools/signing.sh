#!/usr/bin/env bash
#
# signing.sh — the key and the tool that sign the site, for sign-site.sh and
# preset-signing-passphrase.sh. Sourced, after site-paths.sh, not run:
#
#   source "$(dirname "$0")/site-paths.sh"
#   source "$(dirname "$0")/signing.sh"
#
#   SIGNING_TOOL      gpg or sq: $SIGNING_TOOL, else site.yaml's signing-tool
#                     (gpg when the config does not say, as a stubbed one in
#                     the tests does not)
#   SIGNING_KEY       $SIGNING_KEY, else site.yaml's signing-fingerprint
#                     without its spaces. For gpg the signing subkey's
#                     fingerprint; for sq the certificate's, since sq signs
#                     with a certificate and picks its signing subkey itself
#   GNUPGHOME         gpg's home: $HOME/.gnupg-signing
#   SQ_SIGNING_HOME   sq's home: $HOME/.sequoia-signing
#   sign_detached IN OUT
#                     write an armored detached signature of IN to OUT,
#                     never prompting
#   signing_cache_file
#                     sq: where the preset keeps the passphrase
#   fresh_signing_cache
#                     sq: that file, if it is there and younger than
#                     SIGNING_PASSWORD_TTL minutes (1440, gpg-agent's 24 h
#                     preset); a stale one is deleted
#
# gpg keeps a preset passphrase in its agent. sq has no agent cache: each
# invocation unlocks the key again. So the preset writes the passphrase to a
# file only the user can read, in the per-user runtime directory (a tmpfs,
# gone at reboot), and each signature reads it on a file descriptor; it is
# never in an argument, the environment, or a file on disk. Without that
# file sq signs only with a key that has no passphrase.

GNUPGHOME="${GNUPGHOME:-$HOME/.gnupg-signing}"
SQ_SIGNING_HOME="${SQ_SIGNING_HOME:-$HOME/.sequoia-signing}"
SIGNING_PASSWORD_TTL="${SIGNING_PASSWORD_TTL:-1440}"

if [ -z "${SIGNING_TOOL:-}" ]; then
    SIGNING_TOOL="$(site_config signing-tool 2>/dev/null || true)"
    SIGNING_TOOL="${SIGNING_TOOL:-gpg}"
fi
case "$SIGNING_TOOL" in
    gpg|sq) ;;
    *) echo "Error: signing-tool must be gpg or sq, not '$SIGNING_TOOL'." >&2; exit 1 ;;
esac

SIGNING_KEY="${SIGNING_KEY:-$(site_config signing-fingerprint | tr -d ' ')}"

signing_cache_file() {
    if [ -z "${XDG_RUNTIME_DIR:-}" ] || [ ! -d "$XDG_RUNTIME_DIR" ]; then
        return 1
    fi
    printf '%s\n' "$XDG_RUNTIME_DIR/ozymandias-signing/$SIGNING_KEY"
}

fresh_signing_cache() {
    local file
    file="$(signing_cache_file)" || return 1
    [ -f "$file" ] || return 1
    if [ -n "$(find "$file" -mmin "+$SIGNING_PASSWORD_TTL" 2>/dev/null)" ]; then
        rm -f "$file"
        return 1
    fi
    printf '%s\n' "$file"
}

# The passphrase file sign_detached hands sq, if any: set by the caller
# (sign-site.sh finds it once per run), never taken from the environment.
SIGNING_PASSWORD_FILE=""

sign_detached() {
    local in="$1" out="$2"
    if [ "$SIGNING_TOOL" = gpg ]; then
        gpg --homedir "$GNUPGHOME" --batch --yes --detach-sign --armor \
            --local-user "$SIGNING_KEY" --output "$out" "$in"
    elif [ -n "$SIGNING_PASSWORD_FILE" ]; then
        sq --home "$SQ_SIGNING_HOME" --batch --quiet --overwrite --password-file /dev/fd/3 \
            sign --signer "$SIGNING_KEY" --signature-file "$out" "$in" 3<"$SIGNING_PASSWORD_FILE" </dev/null
    else
        sq --home "$SQ_SIGNING_HOME" --batch --quiet --overwrite \
            sign --signer "$SIGNING_KEY" --signature-file "$out" "$in" </dev/null
    fi
}
