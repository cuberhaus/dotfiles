#!/usr/bin/env bash
# Hermetic tests for the Tor Browser step in bootstrap/base_functions (tor_browser_install and
# tor_browser_uninstall): architecture selection, release resolution, WKD key fetch, pinned GPG
# primary key fingerprint enforcement, desktop launcher rewriting, failure paths, uninstall
# behavior, and profile wiring. Nothing here touches the network or the real home folder: uname,
# curl, gpg, gpgconf, and update-desktop-database are replaced by stubs in a temporary directory.
# tar, xz, awk, and python3 are real (curl hands them a genuine .tar.xz archive), and one test
# exercises the real gpg binary against an ephemeral keypair.
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
BOOTSTRAP_DIR="$REPO_ROOT/.local/scripts/bootstrap"
SCRATCH="$(mktemp -d)"
trap 'rm -rf "$SCRATCH"' EXIT

VERSION="16.0.3"
# Tor Browser Developers (signing key) primary fingerprint.
# This second copy makes changing the trust anchor in base_functions a deliberate act that fails
# this test until both agree.
PINNED_FPR="EF6E286DDA85EA2A4BA7DE684E2C6E8793298290"
SUBKEY_FPR="022DA248432D2A0E0F54E65E316C1FACD62D07D9" # gitleaks:allow (public key fingerprint)
WKD_URL="https://openpgpkey.torproject.org/.well-known/openpgpkey/torproject.org/hu/kounek7zrdx745qydx6p59t9mqjpuhdf?l=torbrowser"
METADATA_BASE="https://aus1.torproject.org/torbrowser/update_3/release"
DIST_BASE="https://dist.torproject.org/torbrowser"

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
# => Stubs: commands that could read the host or network
###############################################################

record() { printf '%s\n' "$*" >> "$CALLS"; }

uname() {
    if [ "${1:-}" = -m ]; then
        printf '%s\n' "${FAKE_ARCH:-x86_64}"
        return 0
    fi
    builtin command uname "$@"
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
    case "$url" in
        *.json)
            if [ -n "$FAKE_METADATA_JSON" ]; then
                printf '%s\n' "$FAKE_METADATA_JSON" > "$output"
            else
                printf '{"version": "%s"}\n' "$VERSION" > "$output"
            fi
            ;;
        "$WKD_URL")
            cp "$FIXTURE_KEY" "$output"
            ;;
        *.tar.xz.asc)
            cp "$FIXTURE_SIG" "$output"
            ;;
        *.tar.xz)
            cp "$FIXTURE_ARCHIVE" "$output"
            ;;
        *)
            fail "unexpected curl URL: $url"
            ;;
    esac
}

gpg() {
    if [ -n "${FAKE_REAL_GPG:-}" ]; then
        builtin command gpg "$@"
        return
    fi
    record "gpg $*"
    case " $* " in
        *" --import "*)
            [ -z "${FAKE_GPG_IMPORT_FAIL:-}" ]
            return
            ;;
        *" --verify "*)
            [ -z "${FAKE_GPG_VERIFY_FAIL:-}" ] || return 1
            local fpr="${FAKE_GPG_PRIMARY_FPR:-$PINNED_FPR}"
            printf '[GNUPG:] GOODSIG 316C1FACD62D07D9 Tor Browser Developers\n'
            printf '[GNUPG:] VALIDSIG %s 2026-11-24 1795532131 0 4 0 1 10 00 %s\n' \
                "$SUBKEY_FPR" "$fpr"
            return 0
            ;;
        *)
            fail "unexpected gpg invocation: $*"
            ;;
    esac
}

gpgconf() {
    if [ -n "${FAKE_REAL_GPG:-}" ]; then
        builtin command gpgconf "$@"
        return
    fi
    record "gpgconf $*"
}

update-desktop-database() {
    record "update-desktop-database $*"
}

command() {
    if [ "${1:-}" = -v ] && [ "${2:-}" = tor-browser ]; then
        [ -n "${FAKE_INSTALLED:-}" ]
        return
    fi
    if [ "${1:-}" = -v ] && [ -n "${FAKE_MISSING_TOOL:-}" ] && [ "${2:-}" = "$FAKE_MISSING_TOOL" ]; then
        return 1
    fi
    builtin command "$@"
}

make_archive() {
    local mode="${1:-valid}"
    local bundle="$CASE/archive-source/tor-browser"
    rm -rf "$CASE/archive-source"
    mkdir -p "$bundle/Browser/browser/chrome/icons/default" \
        "$bundle/Browser/TorBrowser/Data/Browser"

    if [ "$mode" != "missing-script" ]; then
        printf '#!/bin/sh\necho "fake tor-browser %s"\n' "$VERSION" > "$bundle/Browser/start-tor-browser"
        chmod 755 "$bundle/Browser/start-tor-browser"
    fi

    cat > "$bundle/Browser/start-tor-browser.desktop" <<'DESKTOP'
#!/usr/bin/env ./Browser/execdesktop
#
# Header comment that should be stripped from the installed launcher.

[Desktop Entry]
Type=Application
Name=Tor Browser Setup
GenericName=Web Browser
Comment=Privacy-focused web browser
Categories=Network;WebBrowser;Security;
Exec=sh -c '"$(dirname "$*")"/Browser/start-tor-browser' dummy %k
X-TorBrowser-ExecShell=./Browser/start-tor-browser --detach
Icon=web-browser
StartupNotify=true
StartupWMClass=Tor Browser

[Desktop Action new-window]
Name=New Window
Exec=tor-browser --new-window
DESKTOP

    if [ "$mode" != "missing-icon" ]; then
        printf 'fake-png\n' > "$bundle/Browser/browser/chrome/icons/default/default128.png"
    fi

    FIXTURE_ARCHIVE="$CASE/archive.tar.xz"
    FIXTURE_KEY="$CASE/key.gpg"
    FIXTURE_SIG="$CASE/archive.tar.xz.asc"
    printf 'fake-key\n' > "$FIXTURE_KEY"
    printf 'fake-sig\n' > "$FIXTURE_SIG"

    if [ "$mode" = "corrupt" ]; then
        printf 'not a valid xz archive\n' > "$FIXTURE_ARCHIVE"
    else
        tar -cJf "$FIXTURE_ARCHIVE" -C "$CASE/archive-source" tor-browser
    fi
}

new_case() {
    CASE="$SCRATCH/$1"
    mkdir -p "$CASE/home"
    export HOME="$CASE/home"
    unset XDG_DATA_HOME TOR_BROWSER_VERSION
    CALLS="$CASE/calls.log"
    : > "$CALLS"
    FAKE_ARCH=""
    FAKE_INSTALLED=""
    FAKE_MISSING_TOOL=""
    FAKE_METADATA_JSON=""
    FAKE_CURL_FAIL_ON=""
    FAKE_GPG_IMPORT_FAIL=""
    FAKE_GPG_VERIFY_FAIL=""
    FAKE_GPG_PRIMARY_FPR=""
    FAKE_REAL_GPG=""
    make_archive valid
}

calls() { cat "$CALLS"; }

run_install() {
    STATUS=0
    OUTPUT="$(tor_browser_install 2>&1)" || STATUS=$?
}

assert_nothing_installed() {
    assert_no_file "$HOME/.local/share/tor-browser" "$1: program directory"
    assert_no_file "$HOME/.local/bin/tor-browser" "$1: binary link"
    assert_no_file "$HOME/.local/share/applications/tor-browser.desktop" "$1: desktop entry"
    assert_no_file "$HOME/.local/share/tor-browser.partial" "$1: partial work directory"
}

###############################################################
# => tor_browser_install
###############################################################

test_an_installed_tor_browser_is_left_alone() {
    new_case already-installed-cmd
    FAKE_INSTALLED=1
    run_install
    assert_equals 0 "$STATUS" 'already-installed command returns 0'
    assert_contains "$OUTPUT" 'already installed' 'skip message'
    assert_equals '' "$(calls)" 'no commands run when tor-browser is on PATH'

    new_case already-installed-link
    mkdir -p "$HOME/.local/bin"
    printf '#!/bin/sh\n' > "$HOME/.local/bin/tor-browser"
    chmod 755 "$HOME/.local/bin/tor-browser"
    run_install
    assert_equals 0 "$STATUS" 'existing ~/.local/bin/tor-browser returns 0'
    assert_equals '' "$(calls)" 'no commands run when ~/.local/bin/tor-browser exists'

    new_case already-installed-bundle
    mkdir -p "$HOME/.local/share/tor-browser/Browser"
    printf '#!/bin/sh\n' > "$HOME/.local/share/tor-browser/Browser/start-tor-browser"
    chmod 755 "$HOME/.local/share/tor-browser/Browser/start-tor-browser"
    run_install
    assert_equals 0 "$STATUS" 'existing bundle executable returns 0'
    assert_equals '' "$(calls)" 'no commands run when bundle already exists'
}

test_installs_x86_64_release() {
    new_case install-x86_64
    run_install

    assert_equals 0 "$STATUS" "install succeeded: $OUTPUT"
    assert_contains "$(calls)" "curl ${METADATA_BASE}/download-linux-x86_64.json" 'fetched x86_64 metadata'
    assert_contains "$(calls)" "curl ${WKD_URL}" 'fetched WKD signing key'
    assert_contains "$(calls)" "curl ${DIST_BASE}/${VERSION}/tor-browser-linux-x86_64-${VERSION}.tar.xz" 'fetched x86_64 archive'
    assert_contains "$(calls)" "curl ${DIST_BASE}/${VERSION}/tor-browser-linux-x86_64-${VERSION}.tar.xz.asc" 'fetched x86_64 signature'
    assert_contains "$(calls)" 'gpg --batch --no-tty --quiet --import' 'imported signing key'
    assert_contains "$(calls)" 'gpg --batch --no-tty --status-fd 1 --verify' 'verified archive signature'
    assert_contains "$(calls)" "update-desktop-database $HOME/.local/share/applications" 'refreshed desktop database'

    assert_equals "$HOME/.local/share/tor-browser/Browser/start-tor-browser" \
        "$(readlink "$HOME/.local/bin/tor-browser")" \
        '.local/bin/tor-browser points into .local/share/tor-browser'
    assert_equals "fake tor-browser $VERSION" "$("$HOME/.local/bin/tor-browser")" 'unpacked launcher runs'
    assert_no_file "$HOME/.local/share/tor-browser.partial" 'partial directory cleaned up'

    local desktop
    desktop="$(cat "$HOME/.local/share/applications/tor-browser.desktop")"
    assert_not_contains "$desktop" '#!/usr/bin/env' 'desktop entry strips shell shebang'
    assert_not_contains "$desktop" 'Tor Browser Setup' 'desktop entry replaces setup name'
    assert_not_contains "$desktop" 'X-TorBrowser-ExecShell=' 'desktop entry strips X-TorBrowser-ExecShell'
    assert_contains "$desktop" 'Name=Tor Browser' 'desktop entry sets clean Name'
    assert_contains "$desktop" "Exec=$HOME/.local/bin/tor-browser %u" 'desktop entry sets Exec'
    assert_contains "$desktop" "TryExec=$HOME/.local/bin/tor-browser" 'desktop entry sets TryExec'
    assert_contains "$desktop" \
        "Icon=$HOME/.local/share/tor-browser/Browser/browser/chrome/icons/default/default128.png" \
        'desktop entry sets absolute Icon path'
    assert_contains "$desktop" 'Exec=tor-browser --new-window' 'desktop actions outside [Desktop Entry] stay untouched'
}

test_installs_aarch64_release() {
    new_case install-aarch64
    FAKE_ARCH=aarch64
    run_install

    assert_equals 0 "$STATUS" "aarch64 install succeeded: $OUTPUT"
    assert_contains "$(calls)" "curl ${METADATA_BASE}/download-linux-aarch64.json" 'fetched aarch64 metadata'
    assert_contains "$(calls)" "curl ${DIST_BASE}/${VERSION}/tor-browser-linux-aarch64-${VERSION}.tar.xz" 'fetched aarch64 archive'
    assert_contains "$(calls)" "curl ${DIST_BASE}/${VERSION}/tor-browser-linux-aarch64-${VERSION}.tar.xz.asc" 'fetched aarch64 signature'
    assert_file "$HOME/.local/bin/tor-browser" 'aarch64 symlink created'
}

test_version_override_skips_metadata_fetch() {
    new_case version-override
    TOR_BROWSER_VERSION="16.0.9"
    run_install

    assert_equals 0 "$STATUS" "override install succeeded: $OUTPUT"
    assert_not_contains "$(calls)" 'download-linux-' 'metadata JSON is skipped when TOR_BROWSER_VERSION is set'
    assert_contains "$(calls)" "curl ${DIST_BASE}/16.0.9/tor-browser-linux-x86_64-16.0.9.tar.xz" 'fetched pinned override version'
}

test_rejects_unsupported_architecture() {
    new_case unsupported-arch
    FAKE_ARCH=armv7l
    run_install

    assert_equals 1 "$STATUS" 'unsupported architecture returns 1'
    assert_contains "$OUTPUT" 'armv7l' 'warning names rejected architecture'
    assert_equals '' "$(calls)" 'no network calls for unsupported architecture'
    assert_nothing_installed 'unsupported architecture'
}

test_rejects_missing_tool() {
    local tool
    for tool in curl gpg tar xz python3; do
        new_case "missing-$tool"
        FAKE_MISSING_TOOL="$tool"
        run_install

        assert_equals 1 "$STATUS" "missing $tool returns 1"
        assert_contains "$OUTPUT" "$tool" "warning names missing $tool"
        assert_equals '' "$(calls)" "no network calls when $tool is missing"
        assert_nothing_installed "missing $tool"
    done
}

test_rejects_invalid_version() {
    local bad
    for bad in '../16.0.3' '16.0.3;id' 'latest' ''; do
        new_case "bad-version-${#bad}-${bad//[^A-Za-z0-9]/x}"
        FAKE_METADATA_JSON="{\"version\": \"$bad\"}"
        run_install

        assert_equals 1 "$STATUS" "bad version [$bad] returns 1"
        assert_contains "$OUTPUT" 'Refusing' "bad version [$bad] is refused"
        assert_not_contains "$(calls)" '.tar.xz' "archive not downloaded for [$bad]"
        assert_nothing_installed "bad version [$bad]"
    done

    new_case bad-json
    FAKE_METADATA_JSON='not json at all'
    run_install
    assert_equals 1 "$STATUS" 'malformed JSON returns 1'
    assert_not_contains "$(calls)" '.tar.xz' 'archive not downloaded for malformed JSON'
    assert_nothing_installed 'malformed JSON'
}

test_download_failures_install_nothing() {
    local target
    for target in 'download-linux-x86_64.json' 'openpgpkey.torproject.org' '.tar.xz.asc' "tor-browser-linux-x86_64-${VERSION}.tar.xz"; do
        new_case "curl-fail-${target//[^A-Za-z0-9]/_}"
        FAKE_CURL_FAIL_ON="$target"
        run_install

        assert_equals 1 "$STATUS" "curl failure on $target returns 1"
        assert_nothing_installed "curl failure on $target"
    done
}

test_gpg_failures_and_rogue_fingerprint_are_rejected() {
    new_case gpg-import-fail
    FAKE_GPG_IMPORT_FAIL=1
    run_install
    assert_equals 1 "$STATUS" 'gpg import failure returns 1'
    assert_nothing_installed 'gpg import failure'

    new_case gpg-verify-fail
    FAKE_GPG_VERIFY_FAIL=1
    run_install
    assert_equals 1 "$STATUS" 'gpg verify failure returns 1'
    assert_nothing_installed 'gpg verify failure'

    new_case gpg-wrong-primary-fpr
    FAKE_GPG_PRIMARY_FPR="AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
    run_install
    assert_equals 1 "$STATUS" 'signature from unpinned primary fingerprint returns 1'
    assert_nothing_installed 'unpinned primary fingerprint'
}

test_real_gpg_rejects_unpinned_key_even_with_valid_signature() {
    if ! builtin command -v gpg &>/dev/null; then
        return 0
    fi
    new_case real-gpg-rogue-key
    local key_dir="$CASE/rogue-gnupg"
    mkdir -p "$key_dir"
    chmod 700 "$key_dir"
    GNUPGHOME="$key_dir" builtin command gpg --batch --no-tty --yes --pinentry-mode loopback \
        --quick-generate-key --passphrase '' 'Rogue Signer <rogue@example.invalid>' ed25519 sign 1d >/dev/null 2>&1
    GNUPGHOME="$key_dir" builtin command gpg --batch --no-tty --export \
        'rogue@example.invalid' > "$FIXTURE_KEY"
    GNUPGHOME="$key_dir" builtin command gpg --batch --no-tty --yes --pinentry-mode loopback \
        --passphrase '' --armor --detach-sign --output "$FIXTURE_SIG" "$FIXTURE_ARCHIVE" >/dev/null 2>&1
    GNUPGHOME="$key_dir" builtin command gpg --batch --no-tty --verify \
        "$FIXTURE_SIG" "$FIXTURE_ARCHIVE" >/dev/null 2>&1 ||
        fail 'test setup: rogue signature must verify cleanly under its own key'
    GNUPGHOME="$key_dir" builtin command gpgconf --kill all 2>/dev/null || true

    FAKE_REAL_GPG=1
    run_install

    assert_equals 1 "$STATUS" 'real gpg must reject a valid signature from an unpinned key'
    assert_nothing_installed 'real gpg unpinned key'
}

test_corrupt_or_incomplete_archive_installs_nothing() {
    local mode
    for mode in corrupt missing-script missing-icon; do
        new_case "archive-$mode"
        make_archive "$mode"
        run_install

        assert_equals 1 "$STATUS" "$mode archive returns 1"
        assert_nothing_installed "$mode archive"
    done
}

###############################################################
# => tor_browser_uninstall
###############################################################

test_uninstall_removes_bundle_symlink_and_launchers() {
    new_case uninstall-clean
    run_install
    assert_equals 0 "$STATUS" 'install before uninstall'
    printf '[Desktop Entry]\nName=Tor Browser\n' > "$HOME/.local/share/applications/start-tor-browser.desktop"
    mkdir -p "$HOME/.local/share/tor-browser.partial"

    tor_browser_uninstall

    assert_nothing_installed 'after tor_browser_uninstall'
    assert_no_file "$HOME/.local/share/applications/start-tor-browser.desktop" 'upstream launcher removed too'
}

test_uninstall_keeps_foreign_symlink() {
    new_case uninstall-foreign-link
    run_install
    assert_equals 0 "$STATUS" 'install before foreign-link uninstall'
    printf '#!/bin/sh\n' > "$CASE/foreign-tor-browser"
    ln -sf "$CASE/foreign-tor-browser" "$HOME/.local/bin/tor-browser"

    tor_browser_uninstall

    assert_equals "$CASE/foreign-tor-browser" "$(readlink "$HOME/.local/bin/tor-browser")" \
        'a symlink pointing outside ~/.local/share/tor-browser stays'
    assert_no_file "$HOME/.local/share/tor-browser" 'program directory is still removed'
}

test_uninstall_succeeds_when_not_installed() {
    new_case uninstall-absent
    tor_browser_uninstall || fail "uninstall returned $? on a machine without Tor Browser"
}

###############################################################
# => Profile wiring & pinned trust anchor
###############################################################

test_pinned_fingerprint_matches_base_functions() {
    grep -Fq "key_fpr=\"${PINNED_FPR}\"" "$BOOTSTRAP_DIR/base_functions" ||
        fail "base_functions must pin the Tor Browser primary fingerprint $PINNED_FPR"
}

test_linux_desktop_profiles_call_and_offer_uninstall() {
    local profile file
    for profile in ubuntu work arch manjaro; do
        file="$BOOTSTRAP_DIR/$profile"
        grep -Eq '^[[:space:]]*tor_browser_install \|\|$' "$file" ||
            fail "$file must call tor_browser_install and not abort when it fails"
        grep -Fq "tor_browser_install'" "$file" ||
            fail "$file warning must show how to rerun tor_browser_install"

        file="$BOOTSTRAP_DIR/uninstall_${profile}"
        grep -Eq '^[[:space:]]*tor_browser_uninstall[[:space:]]' "$file" ||
            fail "$file must offer tor_browser_uninstall"
    done

    if grep -Fq 'tor_browser_install' "$BOOTSTRAP_DIR/ubuntu_windows"; then
        fail 'ubuntu_windows (WSL) must not call tor_browser_install'
    fi
}

test_mac_installs_and_removes_tor_browser_cask() {
    grep -Eq '^[[:space:]]+tor-browser([[:space:]]|$)' "$BOOTSTRAP_DIR/mac_functions" ||
        fail 'mac_functions must install the tor-browser cask'
    if grep -Eq '^[[:space:]]*brew install tor-browser\b' "$BOOTSTRAP_DIR/mac_functions"; then
        fail 'mac_functions optional() must not keep a duplicate brew install tor-browser line'
    fi
    grep -Eq '(^|[[:space:]])tor-browser([[:space:]]|$)' "$BOOTSTRAP_DIR/uninstall_mac_functions" ||
        fail 'uninstall_mac_functions must remove the tor-browser cask'
}

for test_fn in \
    test_an_installed_tor_browser_is_left_alone \
    test_installs_x86_64_release \
    test_installs_aarch64_release \
    test_version_override_skips_metadata_fetch \
    test_rejects_unsupported_architecture \
    test_rejects_missing_tool \
    test_rejects_invalid_version \
    test_download_failures_install_nothing \
    test_gpg_failures_and_rogue_fingerprint_are_rejected \
    test_real_gpg_rejects_unpinned_key_even_with_valid_signature \
    test_corrupt_or_incomplete_archive_installs_nothing \
    test_uninstall_removes_bundle_symlink_and_launchers \
    test_uninstall_keeps_foreign_symlink \
    test_uninstall_succeeds_when_not_installed \
    test_pinned_fingerprint_matches_base_functions \
    test_linux_desktop_profiles_call_and_offer_uninstall \
    test_mac_installs_and_removes_tor_browser_cask; do
    "$test_fn"
done

printf 'tor-browser install tests passed.\n'
