#!/usr/bin/env bash
# Hermetic tests for .local/scripts/install-optional: help output, argument validation,
# empty listing, fzf selection (dry-run, cancel, decline, confirm), and no-fzf text fallback.
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
INSTALL_OPTIONAL="$REPO_ROOT/.local/scripts/install-optional"
SCRATCH="$(mktemp -d)"
trap 'rm -rf "$SCRATCH"' EXIT

fail() {
    printf 'FAIL: %s\n' "$*" >&2
    exit 1
}

assert_contains() {
    case "$1" in
        *"$2"*) ;;
        *) fail "$3: [$2] not found in [$1]" ;;
    esac
}

assert_equals() {
    [ "$1" = "$2" ] || fail "$3: expected [$1], got [$2]"
}

# 1. -h and --help print Usage on stdout, nothing on stderr, exit 0
for flag in -h --help; do
    err_file="$SCRATCH/help.err"
    out="$(bash "$INSTALL_OPTIONAL" "$flag" 2>"$err_file")"
    assert_contains "$out" "Usage: install-optional" "$flag must print usage"
    assert_equals "$(cat "$err_file")" "" "$flag must write nothing to stderr"
done

# 2. Unknown flag exits 2
status=0
bash "$INSTALL_OPTIONAL" --bogus >/dev/null 2>&1 || status=$?
assert_equals "$status" "2" "unknown option must exit 2"

# Fake audit script returning controlled TSV rows
FAKE_AUDIT="$SCRATCH/fake_audit.py"
cat > "$FAKE_AUDIT" <<'EOF'
import os, sys
if "--list-optional" not in sys.argv:
    sys.exit(2)
mode = os.environ.get("FAKE_AUDIT_MODE", "rows")
if mode == "empty":
    sys.exit(0)
sys.stdout.write(
    "apt\tcmatrix\tbloat\tsudo apt-get install -y cmatrix\tMatrix rain\n"
    "apt\tfortune\tbloat\tsudo apt-get install -y fortune\tRandom quotes\n"
    "snap\tandroid-studio\tsnaps\tsudo snap install android-studio --classic\tAndroid IDE\n"
    "snap\tpostman\tsnaps\tsudo snap install postman\tAPI client\n"
)
EOF

FAKE_BIN="$SCRATCH/bin"
NO_FZF_BIN="$SCRATCH/bin-nofzf"
mkdir -p "$FAKE_BIN" "$NO_FZF_BIN"
SUDO_LOG="$SCRATCH/sudo.log"

cat > "$FAKE_BIN/fzf" <<'EOF'
#!/usr/bin/env bash
input="$(cat)"
if [ "${FAKE_FZF_CANCEL:-0}" = "1" ]; then
    exit 130
fi
printf '%s\n' "$input"
EOF

cat > "$FAKE_BIN/sudo" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "$FAKE_SUDO_LOG"
EOF

chmod +x "$FAKE_BIN/fzf" "$FAKE_BIN/sudo"
ln -s "$FAKE_BIN/sudo" "$NO_FZF_BIN/sudo"
ln -s "$(command -v python3)" "$FAKE_BIN/python3"
ln -s "$(command -v python3)" "$NO_FZF_BIN/python3"
ln -s "$(command -v bash)" "$NO_FZF_BIN/bash"
ln -s "$(command -v tr)" "$NO_FZF_BIN/tr"
ln -s "$(command -v cat)" "$NO_FZF_BIN/cat"
ln -s "$(command -v dirname)" "$NO_FZF_BIN/dirname"

# 3. Empty listing prints already installed and exits 0
: > "$SUDO_LOG"
out="$(FAKE_AUDIT_MODE=empty AUDIT_SCRIPT="$FAKE_AUDIT" FAKE_SUDO_LOG="$SUDO_LOG" \
    PATH="$FAKE_BIN:$PATH" bash "$INSTALL_OPTIONAL" --profile work)"
assert_contains "$out" "already installed" "empty listing should report all installed"
assert_equals "$(cat "$SUDO_LOG")" "" "empty listing must not run sudo"

# 4. fzf selection with --dry-run and DRY_RUN=true previews batched apt + per-snap commands
for run_mode in flag env; do
    : > "$SUDO_LOG"
    if [ "$run_mode" = "flag" ]; then
        out="$(AUDIT_SCRIPT="$FAKE_AUDIT" FAKE_SUDO_LOG="$SUDO_LOG" \
            PATH="$FAKE_BIN:$PATH" bash "$INSTALL_OPTIONAL" --profile work --dry-run)"
    else
        out="$(DRY_RUN=true AUDIT_SCRIPT="$FAKE_AUDIT" FAKE_SUDO_LOG="$SUDO_LOG" \
            PATH="$FAKE_BIN:$PATH" bash "$INSTALL_OPTIONAL" --profile work)"
    fi
    assert_contains "$out" "sudo apt-get install -y cmatrix fortune" "dry-run ($run_mode) must batch apt packages"
    assert_contains "$out" "sudo snap install android-studio --classic" "dry-run ($run_mode) must keep --classic"
    assert_contains "$out" "sudo snap install postman" "dry-run ($run_mode) must install postman snap"
    assert_contains "$out" "[DRY RUN]" "dry-run ($run_mode) must note dry run"
    assert_equals "$(cat "$SUDO_LOG")" "" "dry-run ($run_mode) must not call sudo"
done

# 5. fzf cancel (exit 130) exits 0 without invoking sudo
: > "$SUDO_LOG"
out="$(FAKE_FZF_CANCEL=1 AUDIT_SCRIPT="$FAKE_AUDIT" FAKE_SUDO_LOG="$SUDO_LOG" \
    PATH="$FAKE_BIN:$PATH" bash "$INSTALL_OPTIONAL" --profile work)"
assert_contains "$out" "No optional packages selected" "cancel must report nothing selected"
assert_equals "$(cat "$SUDO_LOG")" "" "cancel must not call sudo"

# 6a. Confirmation 'n' aborts without invoking sudo
: > "$SUDO_LOG"
out="$(printf 'n\n' | AUDIT_SCRIPT="$FAKE_AUDIT" FAKE_SUDO_LOG="$SUDO_LOG" \
    PATH="$FAKE_BIN:$PATH" bash "$INSTALL_OPTIONAL" --profile work)"
assert_contains "$out" "cancelled" "declining must report cancellation"
assert_equals "$(cat "$SUDO_LOG")" "" "declining must not call sudo"

# 6b. Confirmation 'y' executes exact batched apt and per-snap commands
: > "$SUDO_LOG"
out="$(printf 'y\n' | AUDIT_SCRIPT="$FAKE_AUDIT" FAKE_SUDO_LOG="$SUDO_LOG" \
    PATH="$FAKE_BIN:$PATH" bash "$INSTALL_OPTIONAL" --profile work)"
assert_contains "$out" "complete" "confirming must report completion"
expected_sudo=$'apt-get install -y cmatrix fortune\nsnap install android-studio --classic\nsnap install postman'
assert_equals "$(cat "$SUDO_LOG")" "$expected_sudo" "confirming must run exact sudo commands"

# 7. Fallback without fzf uses uninstall_tui text checklist
: > "$SUDO_LOG"
out="$(printf '1 3\ny\n' | AUDIT_SCRIPT="$FAKE_AUDIT" FAKE_SUDO_LOG="$SUDO_LOG" \
    PATH="$NO_FZF_BIN" bash "$INSTALL_OPTIONAL" --profile work 2>&1)"
assert_contains "$out" "Optional Packages (work)" "fallback must display checklist header"
expected_fallback=$'apt-get install -y cmatrix\nsnap install android-studio --classic'
assert_equals "$(cat "$SUDO_LOG")" "$expected_fallback" "fallback must install selected items"

printf 'install-optional tests passed.\n'
