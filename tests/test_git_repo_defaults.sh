#!/usr/bin/env bash
# Unit tests for .local/scripts/lib/git-repo-defaults.sh

set -euo pipefail

ROOT=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
# shellcheck source=../.local/scripts/lib/git-repo-defaults.sh
. "$ROOT/.local/scripts/lib/git-repo-defaults.sh"

assert_eq() {
    if [ "$1" != "$2" ]; then
        printf 'FAIL: expected %q got %q\n' "$2" "$1" >&2
        exit 1
    fi
}

tmpdir=$(mktemp -d)
trap 'rm -rf "$tmpdir"' EXIT

mkdir -p "$tmpdir/ws/org/repo/.git" "$tmpdir/ws/cv/.git"
touch "$tmpdir/ws/org/repo/.git/HEAD" "$tmpdir/ws/cv/.git/HEAD"

cd "$tmpdir/ws"
assert_eq "$(resolve_repo_dir "org/repo")" "org/repo"
assert_eq "$(resolve_repo_dir "cuberhaus/cv")" "cv"

assert_eq "$(resolve_repo_subdir "hackathon")" "hackathons"
assert_eq "$(resolve_repo_subdir "python,datathon")" "hackathons"
assert_eq "$(resolve_repo_subdir "upc")" "coursework"
assert_eq "$(resolve_repo_subdir "bachelors-thesis,coursework")" "coursework"
assert_eq "$(resolve_repo_subdir "upc,hackathon")" "hackathons"
assert_eq "$(resolve_repo_subdir "job-search,python")" "personal"
assert_eq "$(resolve_repo_subdir "interview-prep,langgraph")" "personal"
assert_eq "$(resolve_repo_subdir "cv,latex")" "personal"
assert_eq "$(resolve_repo_subdir "resume,json")" "personal"
assert_eq "$(resolve_repo_subdir "upc,cv")" "coursework"
assert_eq "$(resolve_repo_subdir "personal,dotfiles")" ""
assert_eq "$(resolve_repo_subdir "")" ""

mkdir -p "$tmpdir/topic-ws"
cd "$tmpdir/topic-ws"
assert_eq "$(resolve_repo_dir "cuberhaus/new-hack" "hackathons")" "hackathons/new-hack"
assert_eq "$(resolve_repo_dir "cuberhaus/new-course" "coursework")" "coursework/new-course"
mkdir -p "hackathons/nested-hack/.git" "flat-hack/.git" "cuberhaus/owner-hack/.git"
assert_eq "$(resolve_repo_dir "cuberhaus/nested-hack" "hackathons")" "hackathons/nested-hack"
assert_eq "$(resolve_repo_dir "cuberhaus/flat-hack" "hackathons")" "flat-hack"
assert_eq "$(resolve_repo_dir "cuberhaus/owner-hack" "hackathons")" "cuberhaus/owner-hack"
mkdir -p "hackathons/plain-nested" "plain-flat"
assert_eq "$(resolve_repo_dir "cuberhaus/plain-nested" "hackathons")" "hackathons/plain-nested"
assert_eq "$(resolve_repo_dir "cuberhaus/plain-flat" "hackathons")" "plain-flat"
cd "$tmpdir/ws"

git init -q "$tmpdir/work"
mkdir -p "$tmpdir/work/.githooks"
touch "$tmpdir/work/.githooks/pre-commit"

configure_tracked_repo_git "ExampleOrg/work" "$tmpdir/work" team
assert_eq "$(git -C "$tmpdir/work" config core.hooksPath)" ".githooks"
assert_eq "$(git -C "$tmpdir/work" config user.email)" "pcasacubertagil@deloitte.es"
assert_eq "$(git -C "$tmpdir/work" config user.name)" "Pol Casacuberta Gil"

CLONE_TEAM_WORK_GIT_NAME='Custom Name' CLONE_TEAM_WORK_GIT_EMAIL='custom@example.com' \
    configure_tracked_repo_git "ExampleOrg/work" "$tmpdir/work" team
assert_eq "$(git -C "$tmpdir/work" config user.name)" "Custom Name"
assert_eq "$(git -C "$tmpdir/work" config user.email)" "custom@example.com"

# apply-skip-worktree auto-invocation
mkdir -p "$tmpdir/work/.local/scripts"
cat <<'EOF' > "$tmpdir/work/.local/scripts/apply-skip-worktree"
#!/usr/bin/env bash
touch "$1/skip-worktree-executed"
EOF
chmod +x "$tmpdir/work/.local/scripts/apply-skip-worktree"
configure_tracked_repo_git "ExampleOrg/work" "$tmpdir/work" team
if [ ! -f "$tmpdir/work/skip-worktree-executed" ]; then
    printf 'FAIL: apply-skip-worktree was not executed by configure_tracked_repo_git\n' >&2
    exit 1
fi

# stale core.hooksPath unsetting when .githooks is deleted
rm -rf "$tmpdir/work/.githooks"
configure_tracked_repo_git "ExampleOrg/work" "$tmpdir/work" team
assert_eq "$(git -C "$tmpdir/work" config --get core.hooksPath || echo "unset")" "unset"

# lefthook installation when lefthook.yml is present
git init -q "$tmpdir/lefthook-repo"
touch "$tmpdir/lefthook-repo/lefthook.yml"
mkdir -p "$tmpdir/lefthook-repo/node_modules/.bin"
cat <<'EOF' > "$tmpdir/lefthook-repo/node_modules/.bin/lefthook"
#!/usr/bin/env bash
touch "$PWD/lefthook-installed"
EOF
chmod +x "$tmpdir/lefthook-repo/node_modules/.bin/lefthook"
configure_tracked_repo_git "cuberhaus/lefthook-repo" "$tmpdir/lefthook-repo" personal
if [ ! -f "$tmpdir/lefthook-repo/lefthook-installed" ]; then
    printf 'FAIL: lefthook was not installed by configure_tracked_repo_git\n' >&2
    exit 1
fi

# lefthook is found and run when the checkout is given by a relative path too, which is how
# clone-all and clone-team always pass it, and it says nothing: clone-all runs many of these at
# once, and a line from lefthook would land between the status lines. The three ways to find it
# (the repository's own node_modules, lefthook on PATH, npx) are tried one at a time with a PATH
# that holds only git, tr and stand-ins; a real npx would run the node_modules copy by itself and
# hide a broken first branch.
mkdir -p "$tmpdir/rel" "$tmpdir/path-base"
for tool in git tr; do
    ln -s "$(command -v "$tool")" "$tmpdir/path-base/$tool"
done

# stand_in FILE: a program that is noisy on both streams and leaves "NAME-ran" holding the way it
# was started (its own path and arguments) in the folder it ran in.
stand_in() {
    mkdir -p "$(dirname "$1")"
    cat <<'EOF' >"$1"
#!/bin/sh
echo "noise on stdout"
echo "noise on stderr" >&2
printf '%s\n' "$0 $*" >"$PWD/${0##*/}-ran"
EOF
    chmod +x "$1"
}

# lefthook_repo NAME: a repository with a lefthook.yml below $tmpdir/rel.
lefthook_repo() {
    git init -q "$tmpdir/rel/$1"
    touch "$tmpdir/rel/$1/lefthook.yml"
}

# configure_relative NAME PATH: configure that repository by its relative path with PATH as PATH.
# Sets $rel_output to everything it printed.
configure_relative() {
    rel_output=$(cd "$tmpdir/rel" && PATH="$2" configure_tracked_repo_git "cuberhaus/$1" "$1" personal 2>&1)
}

# 1. The repository's own program wins over lefthook and npx on PATH.
stand_in "$tmpdir/bin-all/lefthook"
stand_in "$tmpdir/bin-all/npx"
lefthook_repo own
stand_in "$tmpdir/rel/own/node_modules/.bin/lefthook"
configure_relative own "$tmpdir/bin-all:$tmpdir/path-base"
assert_eq "$(cat "$tmpdir/rel/own/lefthook-ran" 2>/dev/null || echo missing)" "./node_modules/.bin/lefthook install"
[ ! -e "$tmpdir/rel/own/npx-ran" ] || { printf 'FAIL: npx ran although the repository has its own lefthook\n' >&2; exit 1; }
assert_eq "$rel_output" ""

# 2. Without one, lefthook on PATH runs before npx.
lefthook_repo onpath
configure_relative onpath "$tmpdir/bin-all:$tmpdir/path-base"
assert_eq "$(cat "$tmpdir/rel/onpath/lefthook-ran" 2>/dev/null || echo missing)" "$tmpdir/bin-all/lefthook install"
[ ! -e "$tmpdir/rel/onpath/npx-ran" ] || { printf 'FAIL: npx ran although lefthook is on PATH\n' >&2; exit 1; }
assert_eq "$rel_output" ""

# 3. With neither, npx fetches and runs it.
stand_in "$tmpdir/bin-npx/npx"
lefthook_repo viapx
configure_relative viapx "$tmpdir/bin-npx:$tmpdir/path-base"
assert_eq "$(cat "$tmpdir/rel/viapx/npx-ran" 2>/dev/null || echo missing)" "$tmpdir/bin-npx/npx --yes lefthook install"
assert_eq "$rel_output" ""

# 4. With none of them nothing runs and nothing is said.
lefthook_repo nothing
configure_relative nothing "$tmpdir/path-base"
assert_eq "$(find "$tmpdir/rel/nothing" -maxdepth 1 -name '*-ran' | wc -l | tr -d ' ')" "0"
assert_eq "$rel_output" ""

# --- repo_prune_blocker -------------------------------------------------------------------------
prune_git() {
    env GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_SYSTEM=/dev/null \
        GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.invalid \
        GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.invalid \
        git -c advice.ignoredHook=false "$@"
}

assert_blocker() {
    local expected_rc=$1 expected_msg=$2 dir=$3 dry=${4:-0}
    local out rc=0
    out=$(repo_prune_blocker "$dir" "$dry") || rc=$?
    assert_eq "$rc" "$expected_rc"
    assert_eq "$out" "$expected_msg"
}

make_prune_fixture() {
    local name=$1
    prune_git init -q --bare -b main "$tmpdir/prune-remote-$name.git"
    prune_git clone -q "$tmpdir/prune-remote-$name.git" "$tmpdir/prune-$name" 2>/dev/null || true
    if [ ! -d "$tmpdir/prune-$name/.git" ]; then
        mkdir -p "$tmpdir/prune-$name"
    fi
    printf 'one\n' >"$tmpdir/prune-$name/file"
    prune_git -C "$tmpdir/prune-$name" add -A
    prune_git -C "$tmpdir/prune-$name" commit -qm one
    prune_git -C "$tmpdir/prune-$name" branch -M main
    prune_git -C "$tmpdir/prune-$name" push -q -u origin main 2>/dev/null
}

# 1. Clean synced repo is safe.
make_prune_fixture clean
assert_blocker 0 "" "$tmpdir/prune-clean" 0

# 2. Clean repo behind remote is safe.
make_prune_fixture behind
prune_git clone -q "$tmpdir/prune-remote-behind.git" "$tmpdir/prune-behind-pusher" 2>/dev/null
printf 'two\n' >>"$tmpdir/prune-behind-pusher/file"
prune_git -C "$tmpdir/prune-behind-pusher" commit -qam two
prune_git -C "$tmpdir/prune-behind-pusher" push -q origin main 2>/dev/null
assert_blocker 0 "" "$tmpdir/prune-behind" 0

# 3. Dry-run skips fetch, so a broken remote does not block a clean repo.
make_prune_fixture drybroken
prune_git -C "$tmpdir/prune-drybroken" remote set-url origin "$tmpdir/does-not-exist.git"
assert_blocker 0 "" "$tmpdir/prune-drybroken" 1
assert_blocker 1 "fetch failed" "$tmpdir/prune-drybroken" 0

# 4. Non-git directory is blocked.
mkdir -p "$tmpdir/prune-plain"
assert_blocker 1 "not a git repo" "$tmpdir/prune-plain" 0

# 5. Dirty tracked file is blocked.
make_prune_fixture dirty
printf 'edit\n' >>"$tmpdir/prune-dirty/file"
assert_blocker 1 "uncommitted changes" "$tmpdir/prune-dirty" 0

# 6. Untracked file is blocked.
make_prune_fixture untracked
printf 'new\n' >"$tmpdir/prune-untracked/extra"
assert_blocker 1 "uncommitted changes" "$tmpdir/prune-untracked" 0

# 7. Stashed change is blocked.
make_prune_fixture stash
printf 'edit\n' >>"$tmpdir/prune-stash/file"
prune_git -C "$tmpdir/prune-stash" stash push -q -m saved
assert_blocker 1 "has stashes" "$tmpdir/prune-stash" 0

# 8. Unpushed commit on main is blocked.
make_prune_fixture unpushed-main
printf 'ahead\n' >>"$tmpdir/prune-unpushed-main/file"
prune_git -C "$tmpdir/prune-unpushed-main" commit -qam ahead
assert_blocker 1 "unpushed commits" "$tmpdir/prune-unpushed-main" 0

# 9. Unpushed commit on a separate local branch (while main is clean & synced) is blocked.
make_prune_fixture unpushed-branch
prune_git -C "$tmpdir/prune-unpushed-branch" checkout -q -b topic
printf 'topic\n' >"$tmpdir/prune-unpushed-branch/topic"
prune_git -C "$tmpdir/prune-unpushed-branch" add topic
prune_git -C "$tmpdir/prune-unpushed-branch" commit -qm topic
prune_git -C "$tmpdir/prune-unpushed-branch" checkout -q main
assert_blocker 1 "unpushed commits" "$tmpdir/prune-unpushed-branch" 0

# 10. Detached HEAD with unpushed commit is blocked.
make_prune_fixture detached
prune_git -C "$tmpdir/prune-detached" checkout -q --detach HEAD
printf 'det\n' >>"$tmpdir/prune-detached/file"
prune_git -C "$tmpdir/prune-detached" commit -qam det
assert_blocker 1 "unpushed commits" "$tmpdir/prune-detached" 0

# 11. No remote configured is blocked.
prune_git init -q -b main "$tmpdir/prune-noremote"
printf 'x\n' >"$tmpdir/prune-noremote/file"
prune_git -C "$tmpdir/prune-noremote" add file
prune_git -C "$tmpdir/prune-noremote" commit -qm x
assert_blocker 1 "no remote configured" "$tmpdir/prune-noremote" 0
assert_blocker 1 "no remote refs" "$tmpdir/prune-noremote" 1

# 12. Merge/rebase marker is blocked.
make_prune_fixture op
touch "$tmpdir/prune-op/.git/MERGE_HEAD"
assert_blocker 1 "git operation in progress" "$tmpdir/prune-op" 0

printf 'OK: git-repo-defaults\n'
