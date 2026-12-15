#!/usr/bin/env bash
# Hermetic tests for the Antigravity App step in bootstrap/base_functions (antigravity_app_install
# and agy_app_uninstall): architecture selection, manifest resolution, SHA-512 & ELF verification,
# ANTIGRAVITY_APP_RELEASE override & validation, isolated --user-data-dir wrapper, desktop launcher,
# AppArmor userns profile install/removal, failure cleanup, uninstall safety, and profile wiring.
# Nothing here touches the network, /etc, or the real home folder: uname, curl, sudo,
# apparmor_parser, and update-desktop-database are stubbed while python3 runs real SHA-512 checks.
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
BOOTSTRAP_DIR="$REPO_ROOT/.local/scripts/bootstrap"
SCRATCH="$(mktemp -d)"
trap 'rm -rf "$SCRATCH"' EXIT

RELEASE="2.41.1-6030960702128128"
VERSION="2.41.1"
MANIFEST_BASE="https://antigravity-hub-auto-updater-974169037036.us-central1.run.app/manifest"
DIST_BASE="https://storage.googleapis.com/antigravity-public/antigravity-hub"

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
        *.yml)
            if [ -n "$FAKE_MANIFEST_YML" ]; then
                printf '%s\n' "$FAKE_MANIFEST_YML" > "$output"
            else
                local target="linux-x64"
                case "$url" in
                    *arm64*) target="linux-arm" ;;
                esac
                cat > "$output" <<EOF
version: ${VERSION}
files:
  - url: ${DIST_BASE}/${RELEASE}/${target}/Antigravity.AppImage
    sha512: ${FIXTURE_SHA512}
    size: 12345
  - url: ${DIST_BASE}/${RELEASE}/${target}/Antigravity.deb
    sha512: AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA==
    size: 12345
EOF
            fi
            ;;
        *.AppImage)
            cp "$FIXTURE_APPIMAGE" "$output"
            ;;
        *)
            fail "unexpected curl URL: $url"
            ;;
    esac
}

apparmor_parser() {
    record "apparmor_parser $*"
    return 0
}

sudo() {
    record "sudo $*"
    if [ -n "${FAKE_SUDO_FAIL:-}" ]; then
        return 1
    fi
    case "${1:-}" in
        tee|chmod|rm|apparmor_parser)
            "$@"
            ;;
        *)
            return 0
            ;;
    esac
}

update-desktop-database() {
    record "update-desktop-database $*"
}

###############################################################
# => Test fixture builder
###############################################################

GOOD_APPIMAGE="$SCRATCH/good.AppImage"
NON_ELF_APPIMAGE="$SCRATCH/non-elf.AppImage"

# Minimal ELF-prefixed fixture for SHA-512 and magic-byte verification.
printf '\177ELFfake-antigravity-appimage-payload\n' > "$GOOD_APPIMAGE"
printf 'not-an-elf-binary\n' > "$NON_ELF_APPIMAGE"

compute_sha512() {
    python3 -c '
import base64, hashlib, sys
with open(sys.argv[1], "rb") as fh:
    print(base64.b64encode(hashlib.sha512(fh.read()).digest()).decode("ascii"))
' "$1"
}

GOOD_SHA512="$(compute_sha512 "$GOOD_APPIMAGE")"
NON_ELF_SHA512="$(compute_sha512 "$NON_ELF_APPIMAGE")"
BAD_SHA512="BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB=="

reset_case() {
    CASE_DIR="$(mktemp -d "$SCRATCH/case.XXXXXX")"
    export HOME="$CASE_DIR/home"
    export XDG_DATA_HOME="$HOME/.local/share"
    export XDG_CONFIG_HOME="$HOME/.config"
    export ANTIGRAVITY_APP_APPARMOR_DIR="$CASE_DIR/apparmor.d"
    mkdir -p "$HOME" "$XDG_DATA_HOME/icons" "$XDG_CONFIG_HOME" "$ANTIGRAVITY_APP_APPARMOR_DIR"
    CALLS="$CASE_DIR/calls.log"
    : > "$CALLS"
    FAKE_ARCH="x86_64"
    FAKE_CURL_FAIL_ON=""
    FAKE_MANIFEST_YML=""
    FAKE_SUDO_FAIL=""
    FIXTURE_APPIMAGE="$GOOD_APPIMAGE"
    FIXTURE_SHA512="$GOOD_SHA512"
    unset ANTIGRAVITY_APP_RELEASE ANTIGRAVITY_APP_SHA512
}

###############################################################
# => Cases
###############################################################

test_x86_64_installs_appimage_wrapper_launcher_and_apparmor() {
    reset_case

    antigravity_app_install >/dev/null

    local appimage="$HOME/Applications/antigravity-app.AppImage"
    local wrapper="$HOME/.local/bin/antigravity-app"
    local desktop="$XDG_DATA_HOME/applications/antigravity-app.desktop"
    local profile="$ANTIGRAVITY_APP_APPARMOR_DIR/antigravity-app"

    assert_file "$appimage" "installed AppImage"
    assert_file "$wrapper" "launcher wrapper"
    assert_file "$desktop" "desktop entry"
    assert_file "$profile" "AppArmor profile"
    assert_no_file "${appimage}.partial" "staging folder cleaned up"
    [ -x "$appimage" ] || fail "AppImage must be executable"
    [ -x "$wrapper" ] || fail "wrapper must be executable"

    local calls wrapper_text desktop_text profile_text
    calls="$(cat "$CALLS")"
    wrapper_text="$(cat "$wrapper")"
    desktop_text="$(cat "$desktop")"
    profile_text="$(cat "$profile")"

    assert_contains "$calls" "curl ${MANIFEST_BASE}/latest-x64-linux.yml" "x64 manifest fetched"
    assert_contains "$calls" "curl ${DIST_BASE}/${RELEASE}/linux-x64/Antigravity.AppImage" "x64 AppImage fetched"
    assert_contains "$calls" "sudo apparmor_parser -r ${profile}" "AppArmor profile loaded"
    assert_contains "$calls" "update-desktop-database ${XDG_DATA_HOME}/applications" "desktop database refreshed"

    # shellcheck disable=SC2016
    assert_contains "$wrapper_text" '--user-data-dir="${XDG_CONFIG_HOME:-$HOME/.config}/Antigravity-App"' \
        "wrapper isolates Antigravity App profile from IDE config"
    # shellcheck disable=SC2016
    assert_contains "$wrapper_text" '$HOME/Applications/antigravity-app.AppImage' "wrapper targets installed AppImage"

    assert_contains "$desktop_text" "Name=Antigravity App" "desktop entry name"
    assert_contains "$desktop_text" "Exec=${wrapper} %U" "desktop entry Exec"
    assert_contains "$desktop_text" "TryExec=${wrapper}" "desktop entry TryExec"
    assert_contains "$desktop_text" "Icon=${XDG_DATA_HOME}/icons/antigravity-app.png" "desktop entry Icon"

    assert_contains "$profile_text" "abi <abi/4.0>," "AppArmor ABI declaration"
    assert_contains "$profile_text" "profile antigravity-app @{HOME}/Applications/antigravity-app.AppImage flags=(unconfined)" \
        "AppArmor profile attachment"
    assert_contains "$profile_text" "userns," "AppArmor grants userns"
}

test_aarch64_uses_arm_manifest_and_appimage() {
    reset_case
    FAKE_ARCH="aarch64"

    antigravity_app_install >/dev/null

    local calls
    calls="$(cat "$CALLS")"
    assert_contains "$calls" "curl ${MANIFEST_BASE}/latest-arm64-linux-arm64.yml" "arm64 manifest fetched"
    assert_contains "$calls" "curl ${DIST_BASE}/${RELEASE}/linux-arm/Antigravity.AppImage" "arm64 AppImage fetched"
}

test_release_override_skips_manifest_and_validates_format() {
    reset_case
    ANTIGRAVITY_APP_RELEASE="2.40.0-1234567890" ANTIGRAVITY_APP_SHA512="$GOOD_SHA512" \
        antigravity_app_install >/dev/null

    local calls
    calls="$(cat "$CALLS")"
    assert_not_contains "$calls" "latest-x64-linux.yml" "manifest skipped when release is pinned"
    assert_contains "$calls" "curl ${DIST_BASE}/2.40.0-1234567890/linux-x64/Antigravity.AppImage" \
        "pinned release AppImage fetched"

    reset_case
    if ANTIGRAVITY_APP_RELEASE="../evil-1" antigravity_app_install >/dev/null 2>&1; then
        fail "invalid ANTIGRAVITY_APP_RELEASE must fail"
    fi
    assert_no_file "$HOME/Applications/antigravity-app.AppImage" "nothing installed on invalid release"
    assert_no_file "$HOME/Applications/antigravity-app.AppImage.partial" "staging cleaned up on invalid release"
}

test_skips_when_already_installed() {
    reset_case
    antigravity_app_install >/dev/null
    : > "$CALLS"

    antigravity_app_install >/dev/null

    assert_equals "" "$(cat "$CALLS")" "rerun must not fetch or modify anything"
}

test_skips_apparmor_when_dir_absent_and_warns_on_sudo_failure() {
    reset_case
    rm -rf "$ANTIGRAVITY_APP_APPARMOR_DIR"

    antigravity_app_install >/dev/null
    assert_file "$HOME/Applications/antigravity-app.AppImage" "install succeeds without AppArmor"
    assert_not_contains "$(cat "$CALLS")" "apparmor_parser" "AppArmor skipped when /etc/apparmor.d is absent"

    reset_case
    FAKE_SUDO_FAIL=1

    local output
    output="$(antigravity_app_install 2>&1)"
    assert_file "$HOME/Applications/antigravity-app.AppImage" "install still succeeds when sudo fails"
    assert_file "$HOME/.local/bin/antigravity-app" "wrapper still written when sudo fails"
    assert_contains "$output" "sudo apparmor_parser -r" "warning prints AppArmor load command"
}

test_rejects_bad_checksum_non_elf_unsupported_arch_and_bad_manifest() {
    reset_case
    FAKE_ARCH="riscv64"
    if antigravity_app_install >/dev/null 2>&1; then
        fail "unsupported architecture must fail"
    fi
    assert_equals "" "$(cat "$CALLS")" "unsupported architecture makes no network calls"

    reset_case
    FAKE_MANIFEST_YML="version: 2.41.1
files:
  - url: https://evil.example/antigravity-hub/2.41.1-1/linux-x64/Antigravity.AppImage
    sha512: ${GOOD_SHA512}"
    if antigravity_app_install >/dev/null 2>&1; then
        fail "untrusted host in manifest must be rejected"
    fi
    assert_no_file "$HOME/Applications/antigravity-app.AppImage.partial" "staging cleaned after bad manifest"

    reset_case
    FIXTURE_SHA512="$BAD_SHA512"
    if antigravity_app_install >/dev/null 2>&1; then
        fail "SHA-512 mismatch must fail"
    fi
    assert_no_file "$HOME/Applications/antigravity-app.AppImage" "no AppImage installed on SHA-512 mismatch"
    assert_no_file "$HOME/Applications/antigravity-app.AppImage.partial" "staging cleaned on SHA-512 mismatch"

    reset_case
    FIXTURE_APPIMAGE="$NON_ELF_APPIMAGE"
    FIXTURE_SHA512="$NON_ELF_SHA512"
    if antigravity_app_install >/dev/null 2>&1; then
        fail "non-ELF download must fail"
    fi
    assert_no_file "$HOME/Applications/antigravity-app.AppImage" "no AppImage installed on non-ELF payload"
    assert_no_file "$HOME/Applications/antigravity-app.AppImage.partial" "staging cleaned on non-ELF payload"

    reset_case
    FAKE_CURL_FAIL_ON="Antigravity.AppImage"
    if antigravity_app_install >/dev/null 2>&1; then
        fail "AppImage download failure must fail"
    fi
    assert_no_file "$HOME/Applications/antigravity-app.AppImage" "no AppImage created on download failure"
    assert_no_file "$HOME/Applications/antigravity-app.AppImage.partial" "staging cleaned on download failure"
}

test_uninstall_removes_appimage_legacy_dir_apparmor_and_keeps_profile_and_foreign_wrapper() {
    reset_case
    antigravity_app_install >/dev/null
    mkdir -p "$HOME/.local/opt/antigravity-app" "$XDG_CONFIG_HOME/Antigravity-App"
    printf 'legacy\n' > "$HOME/.local/opt/antigravity-app/antigravity"
    printf 'user-prefs\n' > "$XDG_CONFIG_HOME/Antigravity-App/Preferences"

    agy_app_uninstall

    assert_no_file "$HOME/Applications/antigravity-app.AppImage" "AppImage removed"
    assert_no_file "$HOME/.local/opt/antigravity-app" "legacy tarball dir removed"
    assert_no_file "$HOME/.local/bin/antigravity-app" "managed wrapper removed"
    assert_no_file "$XDG_DATA_HOME/applications/antigravity-app.desktop" "desktop entry removed"
    assert_no_file "$ANTIGRAVITY_APP_APPARMOR_DIR/antigravity-app" "AppArmor profile removed"
    assert_contains "$(cat "$CALLS")" "sudo apparmor_parser -R ${ANTIGRAVITY_APP_APPARMOR_DIR}/antigravity-app" \
        "AppArmor profile unloaded"
    assert_file "$XDG_CONFIG_HOME/Antigravity-App/Preferences" "user profile preserved"

    # A foreign ~/.local/bin/antigravity-app must be left alone.
    mkdir -p "$HOME/.local/bin"
    printf '#!/bin/sh\necho custom\n' > "$HOME/.local/bin/antigravity-app"
    chmod 755 "$HOME/.local/bin/antigravity-app"
    agy_app_uninstall
    assert_file "$HOME/.local/bin/antigravity-app" "foreign wrapper preserved"
}

test_profile_and_uninstaller_wiring() {
    grep -Fq 'antigravity_app_install ||' "$BOOTSTRAP_DIR/base_functions" ||
        fail "common_ai_tools_install must call antigravity_app_install non-fatally"
    grep -Fq 'agy_app_uninstall' "$BOOTSTRAP_DIR/base_functions" ||
        fail "common_ai_tools_uninstall must call agy_app_uninstall"
    grep -Fq 'antigravity_app_install ||' "$BOOTSTRAP_DIR/arch_functions" ||
        fail "arch_functions must call antigravity_app_install non-fatally"
    grep -Fq 'fuse2' "$BOOTSTRAP_DIR/arch_functions" ||
        fail "arch_functions must install fuse2 for AppImages"
    grep -Fq 'agy_app_uninstall' "$BOOTSTRAP_DIR/uninstall_arch_functions" ||
        fail "uninstall_arch_functions must call agy_app_uninstall"
    grep -Fq 'brew install --cask antigravity' "$BOOTSTRAP_DIR/mac_functions" ||
        fail "mac_functions must install the antigravity cask"
    grep -Fq 'antigravity' "$BOOTSTRAP_DIR/uninstall_mac_functions" ||
        fail "uninstall_mac_functions must uninstall the antigravity cask"
    for uninstaller in uninstall_ubuntu uninstall_work uninstall_arch; do
        grep -Fq 'agy_app_uninstall' "$BOOTSTRAP_DIR/$uninstaller" ||
            fail "$uninstaller must offer agy_app_uninstall"
    done
    assert_file "$REPO_ROOT/.local/share/icons/antigravity-app.png" "tracked icon present in repo"
}

test_x86_64_installs_appimage_wrapper_launcher_and_apparmor
test_aarch64_uses_arm_manifest_and_appimage
test_release_override_skips_manifest_and_validates_format
test_skips_when_already_installed
test_skips_apparmor_when_dir_absent_and_warns_on_sudo_failure
test_rejects_bad_checksum_non_elf_unsupported_arch_and_bad_manifest
test_uninstall_removes_appimage_legacy_dir_apparmor_and_keeps_profile_and_foreign_wrapper
test_profile_and_uninstaller_wiring

printf 'PASS: antigravity_app_install tests\n'
