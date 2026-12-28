#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
WORK_BOOTSTRAP="$REPO_ROOT/.local/scripts/bootstrap/work"
WORK_FUNCTIONS="$REPO_ROOT/.local/scripts/bootstrap/work_functions"
WORK_UNINSTALL_FUNCTIONS="$REPO_ROOT/.local/scripts/bootstrap/uninstall_work_functions"
CASE_DIR="$(mktemp -d)"
EVENT_LOG="$CASE_DIR/events.log"
RM_COMMAND="$(command -v rm)"
trap '"$RM_COMMAND" -rf "$CASE_DIR"' EXIT

fail() {
    printf 'FAIL: %s\n' "$*" >&2
    exit 1
}

BASE_FUNCTIONS="$REPO_ROOT/.local/scripts/bootstrap/base_functions"
grep -Fq "if [[ \"\${BASH_SOURCE[0]}\" == \"\$0\" ]]; then" "$WORK_BOOTSTRAP" ||
    fail 'work bootstrap must be sourceable without provisioning the machine'
grep -Fq 'command -v codex &>/dev/null || sudo npm install -g @openai/codex' "$WORK_FUNCTIONS" ||
    fail 'work bootstrap must install the OpenAI Codex CLI'
{ grep -Fq 'common_ai_tools_install' "$WORK_FUNCTIONS" && grep -Fq 'opencode_install' "$BASE_FUNCTIONS" && grep -Fq 'https://opencode.ai/install' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap must install OpenCode'
{ grep -Fq 'common_ai_tools_install' "$WORK_FUNCTIONS" && grep -Fq 'pi_cli_install' "$BASE_FUNCTIONS" && grep -Fq '@earendil-works/pi-coding-agent' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap must install Pi'
{ grep -Fq 'common_ai_tools_install' "$WORK_FUNCTIONS" && grep -Fq 'copilot_cli_install' "$BASE_FUNCTIONS" && grep -Fq '@github/copilot' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap must install GitHub Copilot CLI'
{ grep -Fq 'common_ai_tools_install' "$WORK_FUNCTIONS" && grep -Fq 'aider_cli_install' "$BASE_FUNCTIONS" && grep -Fq 'aider-chat' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap must install Aider'
grep -Fq 'sudo npm uninstall -g cline markdownlint-cli2 @openai/codex' "$WORK_UNINSTALL_FUNCTIONS" ||
    fail 'work bootstrap uninstall must remove the OpenAI Codex CLI'
{ grep -Fq 'common_ai_tools_uninstall' "$WORK_UNINSTALL_FUNCTIONS" && grep -Fq '.opencode' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap uninstall must clean up OpenCode'
{ grep -Fq 'common_ai_tools_uninstall' "$WORK_UNINSTALL_FUNCTIONS" && grep -Fq '@earendil-works/pi-coding-agent' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap uninstall must clean up Pi'
{ grep -Fq 'common_ai_tools_uninstall' "$WORK_UNINSTALL_FUNCTIONS" && grep -Fq '@github/copilot' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap uninstall must clean up GitHub Copilot CLI'
{ grep -Fq 'common_ai_tools_uninstall' "$WORK_UNINSTALL_FUNCTIONS" && grep -Fq 'aider' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap uninstall must clean up Aider'
{ grep -Fq 'ubuntu_cli_base_install' "$WORK_FUNCTIONS" && grep -Fq 'python3-dev' "$BASE_FUNCTIONS"; } ||
    fail "work bootstrap must install the Python headers YouCompleteMe's build needs"
{ grep -Fq 'ubuntu_cli_base_install' "$WORK_FUNCTIONS" && grep -Fq 'python3-pynvim' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap must install the Python provider Neovim needs to load YouCompleteMe'
{ grep -Fq 'ubuntu_python_uninstall' "$WORK_UNINSTALL_FUNCTIONS" && grep -Fq 'python3-dev' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap uninstall must remove the Python headers it installed'
{ grep -Fq 'ubuntu_python_uninstall' "$WORK_UNINSTALL_FUNCTIONS" && grep -Fq 'python3-pynvim' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap uninstall must remove the Neovim Python provider it installed'
{ grep -Fq 'ubuntu_desktop_base_install' "$WORK_FUNCTIONS" && grep -Fq 'thunderbird' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap must install Thunderbird'
{ grep -Fq 'ubuntu_desktop_base_uninstall' "$WORK_UNINSTALL_FUNCTIONS" && grep -Fq 'thunderbird' "$BASE_FUNCTIONS"; } ||
    fail 'work bootstrap uninstall must remove Thunderbird'
export HOME="$CASE_DIR/home"
export XDG_CONFIG_HOME="$HOME/.config"
export XDG_STATE_HOME="$HOME/.local/state"
export SHELL=/bin/zsh
mkdir -p "$XDG_CONFIG_HOME"
: > "$EVENT_LOG"

source "$WORK_BOOTSTRAP"

test_unattended_environment_is_noninteractive() {
    local original_path="$PATH"
    local fake_bin="$CASE_DIR/fake-bin"
    local sudo_log="$CASE_DIR/sudo.log"
    local error_log="$CASE_DIR/sudo-error.log"
    mkdir -p "$fake_bin"
    cat > "$fake_bin/privilege-runner" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "$FAKE_SUDO_LOG"
[ "${FAKE_SUDO_FAIL:-false}" != true ]
EOF
    printf '#!/usr/bin/env bash\n' > "$fake_bin/zsh"
    chmod +x "$fake_bin/privilege-runner" "$fake_bin/zsh"

    export PATH="$fake_bin:$PATH"
    export FAKE_SUDO_LOG="$sudo_log"
    export SUDO_COMMAND=privilege-runner
    UNATTENDED=true
    unset DEBIAN_FRONTEND

    work_prepare_environment || fail 'cached sudo credentials should allow unattended mode'
    [ "$DEBIAN_FRONTEND" = noninteractive ] ||
        fail 'unattended mode must export DEBIAN_FRONTEND=noninteractive'
    sudo apt-get update
    $apt example-package
    grep -Fxq -- '-n true' "$sudo_log" || fail 'unattended mode did not preflight sudo -n'
    grep -Fxq -- '-n apt-get update' "$sudo_log" ||
        fail 'unattended mode did not keep subsequent sudo calls noninteractive'
    grep -Fxq -- '-n env DEBIAN_FRONTEND=noninteractive apt-get install -y example-package' "$sudo_log" ||
        fail 'apt installs did not preserve noninteractive Debian behavior through sudo'

    local SHELL=/bin/bash
    local USER=bootstrap-user
    work_configure_default_shell
    grep -Fxq -- "-n chsh -s $fake_bin/zsh bootstrap-user" "$sudo_log" ||
        fail 'unattended shell change did not use noninteractive sudo'

    export FAKE_SUDO_FAIL=true
    if work_prepare_environment 2> "$error_log"; then
        fail 'unattended mode accepted unavailable sudo credentials'
    fi
    grep -Fq 'sudo -v' "$error_log" ||
        fail 'unattended sudo failure did not explain how to authorize it'

    unset -f sudo
    unset FAKE_SUDO_FAIL FAKE_SUDO_LOG DEBIAN_FRONTEND SUDO_COMMAND
    export PATH="$original_path"
}

test_unattended_environment_is_noninteractive

test_dev_tools_preserve_git_credentials() {
    local apt=true
    local fake_bin="$CASE_DIR/git-bin"
    local git_log="$CASE_DIR/git.log"
    local original_path="$PATH"
    mkdir -p "$fake_bin"
    cat > "$fake_bin/git" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "$FAKE_GIT_LOG"
EOF
    cat > "$fake_bin/sudo" <<'EOF'
#!/usr/bin/env bash
exit 0
EOF
    chmod +x "$fake_bin/git" "$fake_bin/sudo"
    export FAKE_GIT_LOG="$git_log"
    export PATH="$fake_bin:$PATH"

    dev_tools_install
    export PATH="$original_path"
    unset FAKE_GIT_LOG
    [ ! -s "$git_log" ] || fail 'dev tools must not configure plaintext Git credential storage'
}

test_cursor_install_detection() {
    local original_path="$PATH"
    local fake_bin="$CASE_DIR/cursor-bin"
    local cursor_app="$HOME/Applications/cursor.AppImage"
    local chmod_command rm_command stat_command truncate_command
    chmod_command="$(command -v chmod)"
    rm_command="$(command -v rm)"
    stat_command="$(command -v stat)"
    truncate_command="$(command -v truncate)"
    mkdir -p "$fake_bin" "$HOME/Applications"
    ln -s "$stat_command" "$fake_bin/stat"
    export PATH="$fake_bin"

    : > "$cursor_app"
    if cursor_is_installed; then
        fail 'a partial Cursor AppImage must not count as installed'
    fi

    "$truncate_command" -s 1048576 "$cursor_app"
    cursor_is_installed || fail 'a complete Cursor AppImage was not detected'

    "$rm_command" -f "$cursor_app"
    printf '#!/usr/bin/env bash\n' > "$fake_bin/cursor"
    "$chmod_command" +x "$fake_bin/cursor"
    cursor_is_installed || fail 'the installed Cursor command was not detected'

    export PATH="$original_path"
    { grep -Fq 'common_ai_tools_install' "$WORK_FUNCTIONS" &&
        grep -Fq 'if ! cursor_is_installed; then' "$BASE_FUNCTIONS"; } ||
        fail 'the Cursor installer must use the shared installed check'
}

test_workspace_is_cloned_before_sync() {
    local fake_bin="$CASE_DIR/workspace-bin"
    local gh_log="$CASE_DIR/gh.log"
    local restore_attempt_log="$CASE_DIR/workspace-restore-attempt.log"
    local restore_failure_marker="$CASE_DIR/workspace-restore-failed"
    local restore_log="$CASE_DIR/workspace-restore.log"
    local sync_log="$CASE_DIR/workspace-sync.log"
    local workspace_dir="$CASE_DIR/cuberhaus-workspace"
    local make_command
    make_command="$(command -v make)"
    mkdir -p "$fake_bin"
    cat > "$fake_bin/gh" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "$FAKE_GH_LOG"
mkdir -p "$4/.git"
cat > "$4/Makefile" <<'WORKSPACE_MAKEFILE'
.RECIPEPREFIX := >
skills-restore:
>@printf 'attempt\n' >> "$$FAKE_WORKSPACE_RESTORE_ATTEMPT_LOG"
>@test -e "$$FAKE_WORKSPACE_RESTORE_FAILURE_MARKER" || { touch "$$FAKE_WORKSPACE_RESTORE_FAILURE_MARKER"; exit 1; }
>@mkdir -p .agents/skills
>@printf 'restore\n' >> "$$FAKE_WORKSPACE_RESTORE_LOG"
WORKSPACE_MAKEFILE
cat > "$4/sync.sh" <<'SYNC_SCRIPT'
#!/usr/bin/env bash
[ -s "$FAKE_WORKSPACE_RESTORE_LOG" ] || {
    printf 'skills must be restored before sync\n' >&2
    exit 1
}
printf 'sync\n' >> "$FAKE_WORKSPACE_SYNC_LOG"
SYNC_SCRIPT
chmod +x "$4/sync.sh"
EOF
    chmod +x "$fake_bin/gh"

    export FAKE_GH_LOG="$gh_log"
    export FAKE_WORKSPACE_RESTORE_ATTEMPT_LOG="$restore_attempt_log"
    export FAKE_WORKSPACE_RESTORE_FAILURE_MARKER="$restore_failure_marker"
    export FAKE_WORKSPACE_RESTORE_LOG="$restore_log"
    export FAKE_WORKSPACE_SYNC_LOG="$sync_log"
    if PATH="$fake_bin:$PATH" "$make_command" --no-print-directory -C "$REPO_ROOT" \
        bootstrap-workspace CUBERHAUS_WORKSPACE_DIR="$workspace_dir"; then
        fail 'bootstrap must fail when initial workspace skill restoration fails'
    fi
    [ ! -s "$sync_log" ] || fail 'workspace sync must not run after failed skill restoration'

    PATH="$fake_bin:$PATH" "$make_command" --no-print-directory -C "$REPO_ROOT" \
        bootstrap-workspace CUBERHAUS_WORKSPACE_DIR="$workspace_dir"
    PATH="$fake_bin:$PATH" "$make_command" --no-print-directory -C "$REPO_ROOT" \
        bootstrap-workspace CUBERHAUS_WORKSPACE_DIR="$workspace_dir"

    [ "$(grep -c '^repo clone cuberhaus/cuberhaus-workspace ' "$gh_log")" -eq 1 ] ||
        fail 'workspace repository must be cloned exactly once'
    [ "$(grep -c '^attempt$' "$restore_attempt_log")" -eq 2 ] ||
        fail 'workspace skill restoration must retry after an interrupted first attempt'
    [ "$(grep -c '^restore$' "$restore_log")" -eq 1 ] ||
        fail 'workspace skills must not be reinstalled after restoration succeeds'
    [ "$(grep -c '^sync$' "$sync_log")" -eq 2 ] ||
        fail 'workspace repository must be synced on every invocation'
    [ "$(grep -c 'bootstrap-workspace' "$REPO_ROOT/Makefile")" -ge 7 ] ||
        fail 'all OS bootstrap targets must use the shared workspace prerequisite'
    grep -Fq 'RESTORE_WORKSPACE_SKILLS ?= 1' "$REPO_ROOT/Makefile" ||
        fail 'workspace skill installation must be enabled by default'

    unset FAKE_GH_LOG FAKE_WORKSPACE_RESTORE_ATTEMPT_LOG
    unset FAKE_WORKSPACE_RESTORE_FAILURE_MARKER FAKE_WORKSPACE_RESTORE_LOG
    unset FAKE_WORKSPACE_SYNC_LOG
}

## The real vim_install must reuse the shared step that installs the plugins and
## builds YouCompleteMe; this runs before the stage stubs replace it below.
test_vim_install_runs_the_shared_plugin_step() {
    local output
    output="$(
        info() { :; }
        vim_plugins_install() { printf 'shared-plugin-step\n'; }
        vim_install
    )"
    [ "$output" = shared-plugin-step ] ||
        fail "work vim_install must run the shared plugin and YouCompleteMe step, got: $output"
}

test_dev_tools_preserve_git_credentials
test_cursor_install_detection
test_workspace_is_cloned_before_sync
test_vim_install_runs_the_shared_plugin_step

git check-ignore -q \
    .config/systemd/user/timers.target.wants/cuberhaus-workspace-pull.timer ||
    fail 'runtime systemd timer links must be ignored'

record() {
    printf '%s\n' "$1" >> "$EVENT_LOG"
}

# Every stage below is stubbed, so nothing in this section may reach the real sudo. A stage
# added to work_main and forgotten here would otherwise run for real: on a machine whose sudo
# credentials are cached it would change /etc and the installed packages (the NVIDIA Container
# Toolkit stage tried to rewrite /etc/apt/sources.list.d five times per run). An unexpected
# call becomes an event instead, which fails the comparison of the stages below.
sudo() {
    record "unexpected-sudo:$*"
    printf 'unexpected sudo call in the work orchestration test: sudo %s\n' "$*" >&2
    return 1
}

bootstrap_enable_logging() { record 'logging'; }
work_prepare_environment() { record 'prepare-environment'; }
configure_dual_boot_utc_rtc() { record 'dual-boot'; }
work_update_system() { record 'system-update'; }
bootstrap_stow_checkout() { record "stow:$1:$SKIP_STOW"; }
install_preparation() { record 'preparation'; }
configure_inotify_watches() { record 'inotify'; }
shutdown_fix() { record 'shutdown-fix'; }
brightness_fix() { record 'brightness-fix'; }
asusctl_install() { record 'asusctl'; }
asusctl_lighting() { record 'asusctl-lighting'; }
nvidia_install() { record 'nvidia-install'; }
nvidia_display_config() { record 'nvidia-display'; }
dev_tools_install() { record 'dev-tools'; }
languagetool_install() { record 'languagetool'; }
sops_install() { record 'sops'; }
work_configure_default_shell() { record 'default-shell'; }
node_install() { record 'node'; }
python_install() { record 'python'; }
vim_install() { record 'vim'; }
docker_install() { record 'docker'; }
nvidia_container_toolkit_install() { record 'nvidia-container-toolkit'; }
gcloud_install() { record 'gcloud'; }
gui_apps_install() { record 'gui-apps'; }
anki_install() { record 'anki'; }
tor_browser_install() { record 'tor-browser'; }
pomotroid_install() { record 'pomotroid'; }
ubuntu_gnome_desktop_install() { record 'gnome-desktop'; }
davinci_resolve_install() { record 'davinci-resolve'; }
obsidian_vault_install() { record 'obsidian-vault'; }
rclone_drive_mount_install() { record 'rclone-drive-mount'; }
thunderbird_restore() { record 'thunderbird-restore'; }
thunderbird_user_js_install() { record 'thunderbird-user-js'; }
anki_restore() { record 'anki-restore'; }
resolve_high_dpi_choice() {
    record "high-dpi-choice:$HIGH_DPI_CHOICE"
    HIGH_DPI=false
}
high_dpi_screen() { record 'high-dpi-apply'; }
apply_skip_worktree() { record 'skip-worktree'; }
gsettings() { printf '1.0\n'; }
info() { :; }

work_main --unattended --no-stow --high-dpi=no </dev/null

[ "$UNATTENDED" = true ] || fail '--unattended was not parsed'
[ "$SKIP_STOW" = true ] || fail '--no-stow was not parsed'
[ "$HIGH_DPI_CHOICE" = no ] || fail '--high-dpi was not parsed'

expected_events=$'logging\nprepare-environment\ndual-boot\nsystem-update\nstow:work:true\npreparation\ninotify\nshutdown-fix\nbrightness-fix\nasusctl\nasusctl-lighting\nnvidia-install\nnvidia-display\ndev-tools\nlanguagetool\nsops\ndefault-shell\nnode\npython\nvim\ndocker\nnvidia-container-toolkit\ngcloud\ngui-apps\nanki\ntor-browser\npomotroid\ngnome-desktop\ndavinci-resolve\nobsidian-vault\nrclone-drive-mount\nthunderbird-restore\nthunderbird-user-js\nanki-restore\nhigh-dpi-choice:no\nskip-worktree'
actual_events="$(cat "$EVENT_LOG")"
[ "$actual_events" = "$expected_events" ] ||
    fail "unexpected work bootstrap stages:\n$actual_events"

grep -Fqx 'export DISTRO=ubuntu' "$XDG_CONFIG_HOME/distro" ||
    fail 'work bootstrap did not write the Ubuntu distro marker'
# DISTRO cannot say "work" (the shell config branches on DISTRO=ubuntu), so the bootstrap
# also records its profile for audit-installation and repair, which read it before DISTRO.
grep -Fqx 'export DOTFILES_PROFILE=work' "$XDG_CONFIG_HOME/distro" ||
    fail 'work bootstrap did not record its profile in the distro file'

# The brightness fix is cosmetic: when it fails, provisioning must warn and carry on.
brightness_fix() { record 'brightness-fix-failed'; return 1; }
warn() { record 'brightness-warning'; }
: > "$EVENT_LOG"
work_main --unattended --no-stow --high-dpi=no </dev/null
grep -Fqx 'brightness-fix-failed' "$EVENT_LOG" || fail 'the failing brightness fix did not run'
grep -Fqx 'brightness-warning' "$EVENT_LOG" || fail 'a failing brightness fix must be reported'
grep -Fqx 'skip-worktree' "$EVENT_LOG" ||
    fail 'a failing brightness fix must not abort the rest of the work bootstrap'

# asusctl needs the network and a few minutes of compiling: when it fails,
# provisioning must warn with the repair command and carry on.
brightness_fix() { record 'brightness-fix'; }
asusctl_install() { record 'asusctl-failed'; return 1; }
warn() { record "asusctl-warning:$*"; }
: > "$EVENT_LOG"
work_main --unattended --no-stow --high-dpi=no </dev/null
grep -Fqx 'asusctl-failed' "$EVENT_LOG" || fail 'the failing asusctl step did not run'
grep -Fqx 'asusctl-warning:asusctl setup failed; rerun it with: make repair REPAIR=asusctl PROFILE=work' "$EVENT_LOG" ||
    fail 'a failing asusctl step must be reported with the command that repairs it'
grep -Fqx 'nvidia-install' "$EVENT_LOG" ||
    fail 'a failing asusctl step must not stop the stages that follow it'
grep -Fqx 'skip-worktree' "$EVENT_LOG" ||
    fail 'a failing asusctl step must not abort the rest of the work bootstrap'

# LanguageTool needs the network: when it fails, provisioning must warn with the command that
# repeats the step and carry on.
languagetool_install() { record 'languagetool-failed'; return 1; }
warn() { record "warning:$*"; }
: > "$EVENT_LOG"
work_main --unattended --no-stow --high-dpi=no </dev/null
grep -Fqx 'languagetool-failed' "$EVENT_LOG" || fail 'the failing LanguageTool step did not run'
grep -Fq "warning:LanguageTool setup failed; rerun it with: bash -c 'source ~/.local/scripts/bootstrap/base_functions; languagetool_install'" "$EVENT_LOG" ||
    fail 'a failing LanguageTool step must be reported with the command that repeats it'
grep -Fqx 'sops' "$EVENT_LOG" ||
    fail 'a failing LanguageTool step must not stop the stages that follow it'
grep -Fqx 'skip-worktree' "$EVENT_LOG" ||
    fail 'a failing LanguageTool step must not abort the rest of the work bootstrap'
languagetool_install() { record 'languagetool'; }
asusctl_install() { record 'asusctl'; }

# The keyboard lighting is cosmetic: when it fails, provisioning must warn with the
# repair command and carry on. It still runs when the asusctl step failed, because
# asusctl may already be installed from an earlier run.
asusctl_install() { record 'asusctl-failed'; return 1; }
asusctl_lighting() { record 'asusctl-lighting-failed'; return 1; }
warn() { record "lighting-warning:$*"; }
: > "$EVENT_LOG"
work_main --unattended --no-stow --high-dpi=no </dev/null
grep -Fqx 'asusctl-lighting-failed' "$EVENT_LOG" ||
    fail 'the keyboard lighting must run even when the asusctl step failed'
grep -Fqx 'lighting-warning:Keyboard lighting failed; rerun it with: make repair REPAIR=asusctl-lighting' "$EVENT_LOG" ||
    fail 'a failing keyboard lighting step must be reported with the command that repairs it'
grep -Fqx 'nvidia-install' "$EVENT_LOG" ||
    fail 'a failing keyboard lighting step must not stop the stages that follow it'
grep -Fqx 'skip-worktree' "$EVENT_LOG" ||
    fail 'a failing keyboard lighting step must not abort the rest of the work bootstrap'
asusctl_install() { record 'asusctl'; }
asusctl_lighting() { record 'asusctl-lighting'; }

# The editor plugins need the network and a long compile: when they fail,
# provisioning must warn with the repair command and carry on.
brightness_fix() { record 'brightness-fix'; }
vim_install() { record 'vim-failed'; return 1; }
warn() { record "vim-warning:$*"; }
: > "$EVENT_LOG"
work_main --unattended --no-stow --high-dpi=no </dev/null
grep -Fqx 'vim-failed' "$EVENT_LOG" || fail 'the failing Vim plugin step did not run'
grep -Fqx 'vim-warning:Vim plugin setup failed; rerun it with: make repair REPAIR=vim PROFILE=work' "$EVENT_LOG" ||
    fail 'a failing Vim plugin step must be reported with the command that repairs it'
grep -Fqx 'docker' "$EVENT_LOG" ||
    fail 'a failing Vim plugin step must not stop the stages that follow it'
grep -Fqx 'skip-worktree' "$EVENT_LOG" ||
    fail 'a failing Vim plugin step must not abort the rest of the work bootstrap'
vim_install() { record 'vim'; }

# The NVIDIA Container Toolkit comes from NVIDIA's own apt repository, so it needs the
# network: when it fails, provisioning must warn with the repair command and carry on.
nvidia_container_toolkit_install() { record 'nvidia-container-toolkit-failed'; return 1; }
warn() { record "toolkit-warning:$*"; }
: > "$EVENT_LOG"
work_main --unattended --no-stow --high-dpi=no </dev/null
grep -Fqx 'nvidia-container-toolkit-failed' "$EVENT_LOG" ||
    fail 'the failing NVIDIA Container Toolkit step did not run'
grep -Fqx 'toolkit-warning:NVIDIA Container Toolkit setup failed; rerun it with: make repair REPAIR=nvidia-container-toolkit' "$EVENT_LOG" ||
    fail 'a failing NVIDIA Container Toolkit step must be reported with the command that repairs it'
grep -Fqx 'gcloud' "$EVENT_LOG" ||
    fail 'a failing NVIDIA Container Toolkit step must not stop the stages that follow it'
grep -Fqx 'skip-worktree' "$EVENT_LOG" ||
    fail 'a failing NVIDIA Container Toolkit step must not abort the rest of the work bootstrap'
nvidia_container_toolkit_install() { record 'nvidia-container-toolkit'; }

# DaVinci Resolve needs a ZIP that only the user can download (Blackmagic asks for a
# registration), so on a fresh machine this step normally fails: provisioning must warn with
# the repair command and carry on.
davinci_resolve_install() { record 'davinci-resolve-failed'; return 1; }
warn() { record "resolve-warning:$*"; }
: > "$EVENT_LOG"
work_main --unattended --no-stow --high-dpi=no </dev/null
grep -Fqx 'davinci-resolve-failed' "$EVENT_LOG" ||
    fail 'the failing DaVinci Resolve step did not run'
grep -Fqx 'resolve-warning:DaVinci Resolve setup failed; rerun it with: make repair REPAIR=davinci-resolve' "$EVENT_LOG" ||
    fail 'a failing DaVinci Resolve step must be reported with the command that repairs it'
grep -Fqx 'obsidian-vault' "$EVENT_LOG" ||
    fail 'a failing DaVinci Resolve step must not stop the stages that follow it'
grep -Fqx 'skip-worktree' "$EVENT_LOG" ||
    fail 'a failing DaVinci Resolve step must not abort the rest of the work bootstrap'
davinci_resolve_install() { record 'davinci-resolve'; }

# Google Drive rclone mount setup may fail if the user systemd bus is unavailable or OAuth
# fails: provisioning must warn with the repair command and carry on.
rclone_drive_mount_install() { record 'rclone-drive-mount-failed'; return 1; }
warn() { record "drive-warning:$*"; }
: > "$EVENT_LOG"
work_main --unattended --no-stow --high-dpi=no </dev/null
grep -Fqx 'rclone-drive-mount-failed' "$EVENT_LOG" ||
    fail 'the failing Google Drive mount step did not run'
grep -Fqx 'drive-warning:Google Drive mount setup failed; rerun it with: make repair REPAIR=drive-mount' "$EVENT_LOG" ||
    fail 'a failing Google Drive mount step must be reported with the command that repairs it'
grep -Fqx 'skip-worktree' "$EVENT_LOG" ||
    fail 'a failing Google Drive mount step must not abort the rest of the work bootstrap'
rclone_drive_mount_install() { record 'rclone-drive-mount'; }

# Anki comes from a GitHub release bundle, so it needs the network: when it fails,
# provisioning must warn with the rerun command and carry on.
anki_install() { record 'anki-failed'; return 1; }
warn() { record "anki-warning:$*"; }
: > "$EVENT_LOG"
work_main --unattended --no-stow --high-dpi=no </dev/null
grep -Fqx 'anki-failed' "$EVENT_LOG" ||
    fail 'the failing Anki step did not run'
grep -Fq "anki-warning:Anki setup failed; rerun it with: bash -c 'source ~/.local/scripts/bootstrap/base_functions; anki_install'" "$EVENT_LOG" ||
    fail 'a failing Anki step must be reported with the command that repeats it'
grep -Fqx 'gnome-desktop' "$EVENT_LOG" ||
    fail 'a failing Anki step must not stop the stages that follow it'
grep -Fqx 'skip-worktree' "$EVENT_LOG" ||
    fail 'a failing Anki step must not abort the rest of the work bootstrap'
anki_install() { record 'anki'; }

# Tor Browser comes from an official Tor Project release bundle, so it needs the network:
# when it fails, provisioning must warn with the rerun command and carry on.
tor_browser_install() { record 'tor-browser-failed'; return 1; }
warn() { record "tor-browser-warning:$*"; }
: > "$EVENT_LOG"
work_main --unattended --no-stow --high-dpi=no </dev/null
grep -Fqx 'tor-browser-failed' "$EVENT_LOG" ||
    fail 'the failing Tor Browser step did not run'
grep -Fq "tor-browser-warning:Tor Browser setup failed; rerun it with: bash -c 'source ~/.local/scripts/bootstrap/base_functions; tor_browser_install'" "$EVENT_LOG" ||
    fail 'a failing Tor Browser step must be reported with the command that repeats it'
grep -Fqx 'gnome-desktop' "$EVENT_LOG" ||
    fail 'a failing Tor Browser step must not stop the stages that follow it'
grep -Fqx 'skip-worktree' "$EVENT_LOG" ||
    fail 'a failing Tor Browser step must not abort the rest of the work bootstrap'
tor_browser_install() { record 'tor-browser'; }

# Pomotroid comes from an official GitHub release AppImage, so it needs the network:
# when it fails, provisioning must warn with the rerun command and carry on.
pomotroid_install() { record 'pomotroid-failed'; return 1; }
warn() { record "pomotroid-warning:$*"; }
: > "$EVENT_LOG"
work_main --unattended --no-stow --high-dpi=no </dev/null
grep -Fqx 'pomotroid-failed' "$EVENT_LOG" ||
    fail 'the failing Pomotroid step did not run'
grep -Fq "pomotroid-warning:Pomotroid setup failed; rerun it with: bash -c 'source ~/.local/scripts/bootstrap/base_functions; pomotroid_install'" "$EVENT_LOG" ||
    fail 'a failing Pomotroid step must be reported with the command that repeats it'
grep -Fqx 'gnome-desktop' "$EVENT_LOG" ||
    fail 'a failing Pomotroid step must not stop the stages that follow it'
grep -Fqx 'skip-worktree' "$EVENT_LOG" ||
    fail 'a failing Pomotroid step must not abort the rest of the work bootstrap'
pomotroid_install() { record 'pomotroid'; }

printf 'Work bootstrap orchestration tests passed.\n'