#!/usr/bin/env bash
# Hermetic tests for the Pomotroid step in bootstrap/base_functions (pomotroid_install and
# pomotroid_uninstall): pinned release, SHA-256 verification before placement, wrapper env
# default and shell syntax, desktop launcher and tracked icon wiring, failure paths,
# uninstall safety, and profile/uninstaller wiring. Nothing here touches the network or the
# real home folder: curl, uname, sha256sum, and update-desktop-database are replaced by stubs
# that act inside a temporary directory and record their calls.
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
BOOTSTRAP_DIR="$REPO_ROOT/.local/scripts/bootstrap"
SCRATCH="$(mktemp -d)"
trap 'rm -rf "$SCRATCH"' EXIT

VERSION="1.7.1"
ASSET="Pomotroid_${VERSION}_amd64.AppImage"
# Second copy of the pinned SHA-256 so bumping base_functions without updating this test fails.
DIGEST="a7d19c65aae9707eb5de524689dbec9db36e90541e9a80a533ba4aee04762266"
RELEASE_URL="https://github.com/Splode/pomotroid/releases/download/v${VERSION}/${ASSET}"

fail() {
    printf 'FAIL: %s\n' "$*" >&2
    exit 1
}

assert_equals() {
    [ "$1" = "$2" ] || fail "$3: expected [$1], got [$2]"
}

assert_contains() {
    case "$1" in
        *"$2"*) ;;
        *) fail "$3: [$2] not found in [$1]" ;;
    esac
}

assert_not_contains() {
    case "$1" in
        *"$2"*) fail "$3: [$2] must not appear in [$1]" ;;
        *) ;;
    esac
}

assert_file() {
    [ -e "$1" ] || [ -L "$1" ] || fail "$2: $1 does not exist"
}

assert_no_file() {
    { [ ! -e "$1" ] && [ ! -L "$1" ]; } || fail "$2: $1 exists"
}

# shellcheck source=/dev/null
source "$BOOTSTRAP_DIR/base_functions"

###############################################################
# => Stubs
###############################################################

record() { printf '%s\n' "$*" >> "$CALLS"; }

uname() {
    [ "${1:-}" = -m ] || return 1
    printf '%s\n' "${FAKE_ARCH:-x86_64}"
}

curl() {
    local output="" url=""
    while [ $# -gt 0 ]; do
        case "$1" in
            --output) output="$2"; shift ;;
            --proto|--proto-redir|--retry) shift ;;
            -*) ;;
            *) url="$1" ;;
        esac
        shift
    done
    record "curl $url"
    if [ -n "${FAKE_CURL_FAIL_ON:-}" ] && [[ "$url" == *"$FAKE_CURL_FAIL_ON"* ]]; then
        return 22
    fi
    cp "$FIXTURE_APPIMAGE" "$output"
}

sha256sum() {
    if [ -n "${FAKE_REAL_SHA256:-}" ]; then
        builtin command sha256sum "$@"
        return
    fi
    local list="${*: -1}" line
    line="$(cat "$list")" || return 1
    record "sha256sum $line"
    [ -f "${line##*  }" ] || return 1
    [ -z "${FAKE_SHA256_FAIL:-}" ]
}

update-desktop-database() {
    record "update-desktop-database $*"
}

###############################################################
# => Sandbox helper
###############################################################

FIXTURE_APPIMAGE="$SCRATCH/fixture.AppImage"
printf '#!/bin/sh\necho pomotroid-fixture\n' > "$FIXTURE_APPIMAGE"
chmod 755 "$FIXTURE_APPIMAGE"

new_case() {
    CASE_DIR="$(mktemp -d "$SCRATCH/case.XXXXXX")"
    export HOME="$CASE_DIR/home"
    export XDG_DATA_HOME="$HOME/.local/share"
    CALLS="$CASE_DIR/calls"
    : > "$CALLS"
    mkdir -p "$HOME"
    unset FAKE_ARCH FAKE_CURL_FAIL_ON FAKE_SHA256_FAIL FAKE_REAL_SHA256
}

run_install() {
    STATUS=0
    OUTPUT="$(pomotroid_install 2>&1)" || STATUS=$?
}

###############################################################
# => Tests
###############################################################

# 1. Happy path (x86_64)
new_case
run_install
assert_equals "$STATUS" "0" "x86_64 install should succeed (output: $OUTPUT)"
calls="$(cat "$CALLS")"
assert_contains "$calls" "curl $RELEASE_URL" "must fetch pinned release URL"
assert_contains "$calls" "sha256sum ${DIGEST}  ${ASSET}" "must verify pinned SHA-256 digest"
assert_contains "$calls" "update-desktop-database $XDG_DATA_HOME/applications" "must refresh desktop database"

appimage="$HOME/Applications/pomotroid.AppImage"
wrapper="$HOME/.local/bin/pomotroid"
desktop="$XDG_DATA_HOME/applications/pomotroid.desktop"
assert_file "$appimage" "AppImage must be installed"
[ -x "$appimage" ] || fail "AppImage must be executable"
assert_file "$wrapper" "wrapper must be installed"
[ -x "$wrapper" ] || fail "wrapper must be executable"
assert_file "$desktop" "desktop launcher must be written"
assert_no_file "${appimage}.partial" "staging dir must be cleaned up"

sh -n "$wrapper" || fail "generated wrapper must pass sh -n"
wrapper_text="$(cat "$wrapper")"
assert_contains "$wrapper_text" 'WEBKIT_DISABLE_DMABUF_RENDERER:=1' "wrapper must default DMABUF disable flag"
assert_contains "$wrapper_text" 'Applications/pomotroid.AppImage' "wrapper must exec installed AppImage"

desktop_text="$(cat "$desktop")"
assert_contains "$desktop_text" "Exec=${wrapper} %U" "desktop Exec must reference wrapper"
assert_contains "$desktop_text" "TryExec=${wrapper}" "desktop TryExec must reference wrapper"
assert_contains "$desktop_text" "Icon=${XDG_DATA_HOME}/icons/pomotroid.png" "desktop Icon must reference tracked icon"

# 2. Idempotent rerun
: > "$CALLS"
run_install
assert_equals "$STATUS" "0" "rerun should succeed"
assert_contains "$OUTPUT" "already installed" "rerun should report skipping"
assert_equals "$(cat "$CALLS")" "" "rerun must not download or refresh again"

# 3. Unsupported architecture
new_case
FAKE_ARCH="aarch64"
run_install
[ "$STATUS" -ne 0 ] || fail "aarch64 must return non-zero"
assert_contains "$OUTPUT" "aarch64" "warning must name unsupported architecture"
assert_not_contains "$(cat "$CALLS")" "curl " "unsupported arch must not call curl"
assert_no_file "$HOME/Applications/pomotroid.AppImage" "unsupported arch must not install AppImage"
assert_no_file "$HOME/.local/bin/pomotroid" "unsupported arch must not install wrapper"
assert_no_file "$XDG_DATA_HOME/applications/pomotroid.desktop" "unsupported arch must not write launcher"

# 4. Download failure
new_case
FAKE_CURL_FAIL_ON="Pomotroid_"
run_install
[ "$STATUS" -ne 0 ] || fail "download failure must return non-zero"
assert_contains "$OUTPUT" "was not installed" "download failure must warn"
assert_no_file "$HOME/Applications/pomotroid.AppImage.partial" "download failure must remove staging dir"
assert_no_file "$HOME/Applications/pomotroid.AppImage" "download failure must not install AppImage"

# 5. Real sha256sum mismatch
new_case
FAKE_REAL_SHA256=1
run_install
[ "$STATUS" -ne 0 ] || fail "real sha256sum mismatch must return non-zero"
assert_contains "$OUTPUT" "was not installed" "checksum failure must warn"
assert_no_file "$HOME/Applications/pomotroid.AppImage.partial" "checksum failure must remove staging dir"
assert_no_file "$HOME/Applications/pomotroid.AppImage" "checksum failure must not install AppImage"
assert_no_file "$HOME/.local/bin/pomotroid" "checksum failure must not install wrapper"

# 6. pomotroid_uninstall removes managed files and keeps user settings
new_case
run_install
assert_equals "$STATUS" "0" "install before uninstall should succeed"
mkdir -p "$HOME/.config/com.splode.pomotroid" "$HOME/.local/share/com.splode.pomotroid"
printf '{}\n' > "$HOME/.config/com.splode.pomotroid/settings.json"
printf 'data\n' > "$HOME/.local/share/com.splode.pomotroid/state.db"
: > "$CALLS"
pomotroid_uninstall
assert_no_file "$HOME/Applications/pomotroid.AppImage" "uninstall must remove AppImage"
assert_no_file "$HOME/.local/bin/pomotroid" "uninstall must remove managed wrapper"
assert_no_file "$XDG_DATA_HOME/applications/pomotroid.desktop" "uninstall must remove desktop launcher"
assert_file "$HOME/.config/com.splode.pomotroid/settings.json" "uninstall must keep config"
assert_file "$HOME/.local/share/com.splode.pomotroid/state.db" "uninstall must keep state"
assert_contains "$(cat "$CALLS")" "update-desktop-database $XDG_DATA_HOME/applications" "uninstall must refresh desktop database"

# 6b. pomotroid_uninstall preserves a foreign ~/.local/bin/pomotroid
new_case
mkdir -p "$HOME/.local/bin" "$HOME/Applications" "$XDG_DATA_HOME/applications"
printf '#!/bin/sh\necho custom-pomotroid\n' > "$HOME/.local/bin/pomotroid"
chmod 755 "$HOME/.local/bin/pomotroid"
touch "$HOME/Applications/pomotroid.AppImage" "$XDG_DATA_HOME/applications/pomotroid.desktop"
pomotroid_uninstall
assert_file "$HOME/.local/bin/pomotroid" "uninstall must preserve foreign wrapper"
assert_no_file "$HOME/Applications/pomotroid.AppImage" "uninstall must remove AppImage even with foreign wrapper"
assert_no_file "$XDG_DATA_HOME/applications/pomotroid.desktop" "uninstall must remove launcher even with foreign wrapper"

# 7. Profile & uninstaller wiring
for profile in ubuntu work; do
    file="$BOOTSTRAP_DIR/$profile"
    grep -Eq '^[[:space:]]*pomotroid_install \|\|$' "$file" ||
        fail "$file must call pomotroid_install and not abort when it fails"
    grep -Fq "pomotroid_install'" "$file" ||
        fail "$file warning must name the pomotroid_install rerun command"
done
for uninstaller in uninstall_ubuntu uninstall_work; do
    file="$BOOTSTRAP_DIR/$uninstaller"
    grep -Eq '^[[:space:]]*pomotroid_uninstall[[:space:]]' "$file" ||
        fail "$file must offer pomotroid_uninstall"
done
for excluded in ubuntu_windows arch manjaro; do
    file="$BOOTSTRAP_DIR/$excluded"
    if grep -Fq 'pomotroid_install' "$file"; then
        fail "$file must not call pomotroid_install"
    fi
done

printf 'Pomotroid installer tests passed.\n'
