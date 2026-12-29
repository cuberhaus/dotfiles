# shellcheck shell=bash
###############################################################
# => Configuration
###############################################################

export HISTCONTROL=ignoredups:erasedups   # no duplicate entries
export EDITOR=vim
export VISUAL=vim
export LESSHISTFILE="-"

if [[ $- == *i* ]]; then
    # Enable Readline not waiting for additional input when a key is pressed.
    bind 'set keyseq-timeout 50'

    # Enable vim mode
    set -o vi

    # Ctrl+L to clear screen in vi mode
    bind -m vi-command 'Control-l: clear-screen'
    bind -m vi-insert 'Control-l: clear-screen'

    # If there are multiple matches for completion, Tab should cycle through them
    bind 'TAB':menu-complete

    # Display a list of the matching files
    bind "set show-all-if-ambiguous on"

    # Perform partial completion on the first Tab press,
    # only start cycling full results on the second Tab press
    bind "set menu-complete-display-prefix on"

    # Complete backwards
    bind '"\e[Z":menu-complete-backward'
fi

# append to the history file, don't overwrite it
shopt -s histappend

# After each command, append to the history file and reread it
PROMPT_COMMAND="${PROMPT_COMMAND:+$PROMPT_COMMAND$'\n'}history -a; history -c; history -r"

# for setting history length see HISTSIZE and HISTFILESIZE in bash(1)
HISTSIZE=8192
HISTFILESIZE=16384

# check the window size after each command and, if necessary,
# update the values of LINES and COLUMNS.
shopt -s checkwinsize

# If set, the pattern "**" used in a pathname expansion context will
# match all files and zero or more directories and subdirectories.
shopt -s globstar

# cd into a directory by just typing its name
shopt -s autocd

# Auto-correct minor typos in cd directory names
shopt -s cdspell

###############################################################
# => Path
###############################################################

[ -d "$HOME/.local/bin" ] && PATH="$HOME/.local/bin:$PATH"
[ -d "$HOME/.local/scripts/bin" ] && PATH="$HOME/.local/scripts/bin:$PATH"

###############################################################
# => Prompt (with git branch)
###############################################################

__git_branch() {
    local branch
    branch=$(git symbolic-ref --short HEAD 2>/dev/null || git rev-parse --short HEAD 2>/dev/null)
    [[ -n "$branch" ]] && printf ' (%s)' "$branch"
}

if [ "$(id -u)" -eq 0 ]; then
    PS1='\[\e[1;31m\]\u\[\e[0m\]@\[\e[1;33m\]\h\[\e[0m\]:\[\e[1;34m\]\w\[\e[0;35m\]$(__git_branch)\[\e[0m\]\$ '
else
    PS1='\[\e[1;32m\]\u\[\e[0m\]@\[\e[1;33m\]\h\[\e[0m\]:\[\e[1;34m\]\w\[\e[0;35m\]$(__git_branch)\[\e[0m\]\$ '
fi

###############################################################
# => Functions
###############################################################

mkcd() { mkdir -pv "$1" && cd "$1" || return; }

extract() {
    if [ ! -f "$1" ]; then
        echo "'$1' is not a valid file"
        return 1
    fi
    case "$1" in
        *.tar.bz2) tar xjf "$1"   ;;
        *.tar.gz)  tar xzf "$1"   ;;
        *.tar.xz)  tar xf "$1"    ;;
        *.tar.zst) unzstd "$1"    ;;
        *.bz2)     bunzip2 "$1"   ;;
        *.rar)     unrar x "$1"   ;;
        *.gz)      gunzip "$1"    ;;
        *.tar)     tar xf "$1"    ;;
        *.tbz2)    tar xjf "$1"   ;;
        *.tgz)     tar xzf "$1"   ;;
        *.zip)     unzip "$1"     ;;
        *.Z)       uncompress "$1";;
        *.7z)      7z x "$1"      ;;
        *.deb)     ar x "$1"      ;;
        *)         echo "'$1' cannot be extracted via extract()" ;;
    esac
}

# Normalize `open` across Linux, macOS, and Windows
if [ ! "$(uname -s)" = 'Darwin' ]; then
    if grep -q Microsoft /proc/version 2>/dev/null; then
        alias open='explorer.exe'
    else
        alias open='xdg-open'
    fi
fi

# `o` with no arguments opens the current directory, otherwise opens the given location
o() {
    if [ $# -eq 0 ]; then
        open . </dev/null &>/dev/null &
    else
        open "$@" </dev/null &>/dev/null &
    fi
}

# BEGIN GENERATED MINI FUNCTIONS (do not edit by hand; run: make sync-mini)
# Pull current repo or recursively pull child repos (parallel)
pull() {
    case ${1:-} in
        -h|--help)
            printf 'Usage: pull [git-recurse options]\n\n'
            printf 'Run git pull in every Git repository below the current directory, in parallel,\n'
            printf 'and list the repositories it updated. The options are those of git-recurse, for\n'
            printf 'example pull -j 6 (see git-recurse --help).\n'
            return 0
            ;;
    esac
    git-recurse "$@" git pull
}

# Recursively add a GitHub PAT token to all repositories
add_pat() {
    local pat="${1:-}"
    # A token never starts with a hyphen, so an option-like word is a mistake and must not be
    # written into every remote as if it were the token.
    case $pat in
        -h|--help)
            printf 'Usage: add_pat TOKEN\n\n'
            printf 'Rewrite the HTTPS GitHub remote (origin) of every repository up to two levels below\n'
            printf 'the current directory so that it carries TOKEN as a personal access token. The token\n'
            printf 'is stored in plain text in each .git/config; logout-all --audit lists such remotes.\n'
            return 0
            ;;
        -*)
            printf 'add_pat: unknown option: %s (try add_pat --help)\n' "$pat" >&2
            return 2
            ;;
    esac
    if [ -z "$pat" ]; then
        echo "Usage: add_pat <token>"
        echo "Recursively changes all https://github.com/... remotes to use the defined PAT."
        return 1
    fi
    printf "\033[34mdepth: 2 \033[0m\n"
    while IFS= read -r -d '' dot_git; do
        local dir
        dir=$(dirname "$dot_git")
        local remote_url
        remote_url=$(git -C "$dir" remote get-url origin 2>/dev/null)
        if [ -n "$remote_url" ]; then
            if [[ "$remote_url" =~ ^https://([^@]+@)?github\.com(/|$) ]]; then
                # Remove any existing credentials and insert new formatting
                local new_url="https://${pat}@github.com${remote_url#*github.com}"
                if [ "$remote_url" != "$new_url" ]; then
                    git -C "$dir" remote set-url origin "$new_url"
                    printf "\033[32m✓ %s\033[0m (remote updated)\n" "$dir"
                else
                    printf "\033[34m- %s\033[0m (already using this token)\n" "$dir"
                fi
            else
                printf "\033[33m! %s\033[0m (ignored: not an HTTPS GitHub remote)\n" "$dir"
            fi
        fi
    done < <(find . -maxdepth 2 -type d -name .git -print0 2>/dev/null)
}

###############################################################
# => Cloning GitHub repositories (clone-all, clone-team)
###############################################################

# Self-contained versions of the clone-all and clone-team scripts in .local/scripts/bin, and of
# the helpers they share (.local/scripts/lib/git-repo-defaults.sh), for a machine that has only
# this file. Both need the GitHub CLI (gh) signed in; clone-team also needs the read:org scope.
# They stay above the aliases on purpose: Bash builds the aliases that exist when a function is
# defined into its body, so a later alias for grep, rm, ... cannot change what runs here.

_clone_repo_subdir() {
    local topics="${1:-}"
    case ",$topics," in
        *,hackathon,*|*,datathon,*)                         printf 'hackathons\n' ;;
        *,upc,*|*,coursework,*)                             printf 'coursework\n' ;;
        *,job-search,*|*,interview-prep,*|*,cv,*|*,resume,*) printf 'personal\n' ;;
        *)                                                  printf '\n' ;;
    esac
}

_clone_repo_dir() {
    local nameWithOwner="$1"
    local subdir="${2:-}"
    local repoName="${nameWithOwner##*/}"
    local preferred="$repoName"
    if [ -n "$subdir" ]; then
        preferred="$subdir/$repoName"
    fi

    if [ -n "$subdir" ] && [ -d "$preferred/.git" ]; then
        printf '%s\n' "$preferred"
    elif [ -d "$nameWithOwner/.git" ]; then
        printf '%s\n' "$nameWithOwner"
    elif [ -d "$repoName/.git" ]; then
        printf '%s\n' "$repoName"
    elif [ -n "$subdir" ] && [ -e "$preferred" ]; then
        printf '%s\n' "$preferred"
    elif [ -e "$nameWithOwner" ]; then
        printf '%s\n' "$nameWithOwner"
    elif [ -e "$repoName" ]; then
        printf '%s\n' "$repoName"
    else
        printf '%s\n' "$preferred"
    fi
}

# Print a short reason and return 1 if removing $1 would risk losing local work;
# otherwise return 0. When $2 is 1 (dry-run), skip fetching so .git is untouched.
_clone_repo_prune_blocker() {
    local dir="$1"
    local is_dry_run="${2:-0}"
    local marker remotes st stashes remote_refs unpushed

    if [ ! -d "$dir/.git" ]; then
        printf 'not a git repo\n'
        return 1
    fi

    for marker in MERGE_HEAD REBASE_HEAD CHERRY_PICK_HEAD REVERT_HEAD rebase-merge rebase-apply BISECT_LOG; do
        if [ -e "$dir/.git/$marker" ]; then
            printf 'git operation in progress\n'
            return 1
        fi
    done

    if [ "$is_dry_run" -ne 1 ]; then
        if ! remotes=$(git -C "$dir" remote 2>/dev/null) || [ -z "$remotes" ]; then
            printf 'no remote configured\n'
            return 1
        fi
        if ! git -C "$dir" fetch --all --prune --quiet >/dev/null 2>&1; then
            printf 'fetch failed\n'
            return 1
        fi
    fi

    if ! st=$(git -C "$dir" status --porcelain --untracked-files=all --ignore-submodules=none 2>/dev/null); then
        printf 'git status failed\n'
        return 1
    fi
    if [ -n "$st" ]; then
        printf 'uncommitted changes\n'
        return 1
    fi

    if ! stashes=$(git -C "$dir" stash list 2>/dev/null); then
        printf 'stash check failed\n'
        return 1
    fi
    if [ -n "$stashes" ]; then
        printf 'has stashes\n'
        return 1
    fi

    if ! git -C "$dir" rev-parse --verify HEAD >/dev/null 2>&1; then
        printf 'no HEAD commit\n'
        return 1
    fi

    if ! remote_refs=$(git -C "$dir" for-each-ref refs/remotes/ 2>/dev/null) || [ -z "$remote_refs" ]; then
        printf 'no remote refs\n'
        return 1
    fi

    if ! unpushed=$(git -C "$dir" rev-list HEAD --branches --not --remotes 2>/dev/null); then
        printf 'rev-list failed\n'
        return 1
    fi
    if [ -n "$unpushed" ]; then
        printf 'unpushed commits\n'
        return 1
    fi

    return 0
}

# identity_scope:
#   personal — cuberhaus/* only (clone-all)
#   team     — cuberhaus/* personal; other orgs work identity (clone-team)
_clone_configure_repo() {
    local nameWithOwner="$1"
    local dir="$2"
    local identity_scope="${3:-personal}"

    if [ ! -d "$dir/.git" ]; then
        return 0
    fi

    if [ -d "$dir/.githooks" ]; then
        git -C "$dir" config core.hooksPath .githooks
    elif [ "$(git -C "$dir" config --get core.hooksPath 2>/dev/null)" = ".githooks" ]; then
        git -C "$dir" config --unset core.hooksPath 2>/dev/null || true
    fi

    if [ -f "$dir/lefthook.yml" ] || [ -f "$dir/.lefthook.yml" ]; then
        # DIR is usually relative (clone-all and clone-team pass "cv"), so look for the program
        # after the cd, not through DIR: "$dir/node_modules/.bin/lefthook" would then be searched
        # for inside DIR itself. Say nothing: clone-all runs many of these at once.
        (
            cd "$dir" || exit 0
            if [ -x ./node_modules/.bin/lefthook ]; then
                ./node_modules/.bin/lefthook install
            elif command -v lefthook >/dev/null 2>&1; then
                lefthook install
            elif command -v npx >/dev/null 2>&1; then
                npx --yes lefthook install
            fi
        ) >/dev/null 2>&1 || true
    fi

    if [ -x "$dir/.local/scripts/apply-skip-worktree" ]; then
        "$dir/.local/scripts/apply-skip-worktree" "$dir"
    fi

    local org="${nameWithOwner%%/*}"
    local git_name="" git_email=""

    case "$identity_scope" in
        team)
            if [ "$org" = "cuberhaus" ]; then
                git_name="cuberhaus"
                git_email="polcg10@gmail.com"
            else
                git_name="${CLONE_TEAM_WORK_GIT_NAME:-Pol Casacuberta Gil}"
                git_email="${CLONE_TEAM_WORK_GIT_EMAIL:-pcasacubertagil@deloitte.es}"
            fi
            ;;
        personal|*)
            if [[ "$nameWithOwner" == cuberhaus/* ]]; then
                git_name="cuberhaus"
                git_email="polcg10@gmail.com"
            fi
            ;;
    esac

    if [ -n "$org" ]; then
        local org_key
        org_key=$(printf '%s' "$org" | tr '[:lower:]' '[:upper:]' | tr -c 'A-Z0-9' '_')
        local var_name="CLONE_GIT_IDENTITY_${org_key}_NAME"
        local var_email="CLONE_GIT_IDENTITY_${org_key}_EMAIL"
        # shellcheck disable=SC2154,SC2295
        if [ -n "${!var_name:-}" ]; then git_name="${!var_name}"; fi
        # shellcheck disable=SC2154,SC2295
        if [ -n "${!var_email:-}" ]; then git_email="${!var_email}"; fi
    fi

    if [ -n "$git_name" ]; then
        git -C "$dir" config user.name "$git_name"
    fi
    if [ -n "$git_email" ]; then
        git -C "$dir" config user.email "$git_email"
    fi
}

# Clone every repository of a GitHub owner, or fast-forward the ones already present, with one
# status line per repository (in parallel). Run it from the directory that holds the checkouts.
# The body is a subshell, so its variables, helper functions and options never reach the shell.
clone-all() (
    usage() {
        cat <<'EOF'
Usage: clone-all [OPTIONS] [OWNER]

Clone every repository of a GitHub owner, or fast-forward the ones already present,
with one status line per repository. Run it from the directory that should hold the
checkouts (for example ~/cuberhaus). New clones are grouped by GitHub topic:
  hackathon, datathon                   -> ./hackathons/<repo>
  upc, coursework                       -> ./coursework/<repo>
  job-search, interview-prep, cv, resume -> ./personal/<repo>
  everything else                       -> ./<repo>
Existing flat git checkouts (./<repo>) matching a topic folder are automatically
moved into it when the destination does not already exist. Owner-nested checkouts
(./<owner>/<repo>) and non-git paths stay where they are.

Options:
  --core          Keep/sync only root and personal/ repos; skip cloning coursework/
                  and hackathons/ repos, and remove existing local checkouts of them
                  only when clean, without stashes or in-progress git operations,
                  and with every local commit already pushed to a remote.
  -n, --dry-run   Preview actions without cloning, pulling, moving, fetching,
                  configuring, or removing anything.
  -h, --help      Show this help and exit.

OWNER defaults to $CLONE_ALL_OWNER, then to the account gh is signed in as.

Environment:
  CLONE_ALL_OWNER    owner to use when no argument is given
  CLONE_ALL_JOBS     parallel jobs (default: CPU count, at least 4, at most 32)
  CLONE_ALL_RETRIES  attempts per repository (default: 3)
EOF
    }

    # A GitHub owner never starts with a hyphen, so an unknown leading hyphen is a mistyped
    # option and must not reach gh as if it were the owner.
    core_only=0
    dry_run=0
    orgname=""
    parsing_opts=1
    while [ "$#" -gt 0 ]; do
        if [ "$parsing_opts" -eq 1 ]; then
            case "$1" in
                -h | --help)
                    usage
                    exit 0
                    ;;
                --core)
                    core_only=1
                    shift
                    continue
                    ;;
                -n | --dry-run)
                    dry_run=1
                    shift
                    continue
                    ;;
                --)
                    parsing_opts=0
                    shift
                    continue
                    ;;
                -*)
                    printf 'clone-all: unknown option: %s (try clone-all --help)\n' "$1" >&2
                    exit 2
                    ;;
            esac
        fi
        if [ -n "$orgname" ]; then
            printf 'clone-all: unexpected argument: %s (try clone-all --help)\n' "$1" >&2
            exit 2
        fi
        orgname="$1"
        shift
    done

    # Cloning/pulling is network + disk bound, not CPU bound, so parallelism
    # well above core count is fine. Default: detected cores (min 4, cap 32).
    # Override with CLONE_ALL_JOBS=N.
    detect_jobs() {
        local n
        n=$(nproc 2>/dev/null) \
            || n=$(getconf _NPROCESSORS_ONLN 2>/dev/null) \
            || n=$(sysctl -n hw.ncpu 2>/dev/null) \
            || n=4
        [ "$n" -lt 4 ] && n=4
        [ "$n" -gt 32 ] && n=32
        echo "$n"
    }
    max_jobs=${CLONE_ALL_JOBS:-$(detect_jobs)}
    clone_retries=${CLONE_ALL_RETRIES:-3}

    if ! command -v gh &>/dev/null; then
        echo "error: gh (GitHub CLI) is not installed" >&2
        exit 1
    fi
    set -o pipefail


    # Owner to clone: explicit arg > CLONE_ALL_OWNER env > the active gh account.
    if [ -z "$orgname" ]; then
        orgname="${CLONE_ALL_OWNER:-}"
    fi
    if [ -z "$orgname" ]; then
        orgname=$(gh api user --jq '.login' 2>/dev/null)
        if [ -z "$orgname" ]; then
            echo "error: could not determine the active gh user (run 'gh auth login' or pass an owner)" >&2
            exit 1
        fi
    fi

    if [ -t 1 ]; then
        C_RESET=$'\033[0m'
        C_GREEN=$'\033[32m'
        C_BLUE=$'\033[34m'
        C_YELLOW=$'\033[33m'
        C_RED=$'\033[31m'
        C_DIM=$'\033[2m'
    else
        C_RESET=''; C_GREEN=''; C_BLUE=''; C_YELLOW=''; C_RED=''; C_DIM=''
    fi

    process_repo() {
        local spec="$1"
        local nameWithOwner="${spec%%|*}"
        local topics=""
        case "$spec" in
            *\|*) topics="${spec#*|}" ;;
        esac
        local subdir dir
        local repoName="${nameWithOwner##*/}"
        local moved=0
        local move_failed=0
        subdir="$(_clone_repo_subdir "$topics")"
        dir="$(_clone_repo_dir "$nameWithOwner" "$subdir")"
        local attempt output="" status=0 label before after blocker

        if [ "$core_only" -eq 1 ] && { [ "$subdir" = "coursework" ] || [ "$subdir" = "hackathons" ]; }; then
            if [ ! -e "$dir" ]; then
                return 0
            fi
            if blocker=$(_clone_repo_prune_blocker "$dir" "$dry_run"); then
                if [ "$dry_run" -eq 1 ]; then
                    label="${C_YELLOW}would remove${C_RESET}"
                elif [ -n "$dir" ] && [ -d "$dir/.git" ]; then
                    if output=$(command rm -rf -- "$dir" 2>&1); then
                        label="${C_YELLOW}removed${C_RESET}"
                    else
                        label="${C_RED}remove failed${C_RESET}"
                        status=1
                    fi
                else
                    label="${C_YELLOW}kept (not a git repo)${C_RESET}"
                fi
            else
                label="${C_YELLOW}kept (${blocker})${C_RESET}"
            fi
            printf '%-22b %s\n' "$label" "$nameWithOwner"
            if [ -n "$output" ] && [ "$status" -ne 0 ]; then
                printf '%s\n' "$output" | sed 's/^/    /'
            fi
            return "$status"
        fi

        if [ "$dry_run" -eq 1 ]; then
            if [ -n "$subdir" ] && [ "$dir" = "$repoName" ] && [ -d "$dir/.git" ] && [ ! -e "$subdir/$repoName" ]; then
                label="${C_BLUE}would move${C_RESET}"
            elif [ -d "$dir/.git" ]; then
                label="${C_DIM}would pull${C_RESET}"
            elif [ -e "$dir" ]; then
                label="${C_YELLOW}skipped (not a git repo)${C_RESET}"
            else
                label="${C_BLUE}would clone${C_RESET}"
            fi
            printf '%-22b %s\n' "$label" "$nameWithOwner"
            return 0
        fi

        if [ -n "$subdir" ] && [ "$dir" = "$repoName" ] && [ -d "$dir/.git" ] && [ ! -e "$subdir/$repoName" ]; then
            mkdir -p "$subdir"
            if output=$(command mv "$dir" "$subdir/$repoName" 2>&1); then
                dir="$subdir/$repoName"
                moved=1
            else
                label="${C_RED}move failed${C_RESET}"
                status=1
                move_failed=1
            fi
        fi

        if [ "$move_failed" -ne 0 ]; then
            :
        elif [ -d "$dir/.git" ]; then
            # A quiet pull prints nothing even when it moves HEAD, so compare HEAD instead.
            before=$(git -C "$dir" rev-parse HEAD 2>/dev/null)
            if output=$(git -C "$dir" pull --ff-only --quiet --jobs=4 2>&1); then
                after=$(git -C "$dir" rev-parse HEAD 2>/dev/null)
                if [ "$moved" -eq 1 ]; then
                    if [ "$before" = "$after" ]; then
                        label="${C_BLUE}moved${C_RESET}"
                    else
                        label="${C_GREEN}moved+updated${C_RESET}"
                    fi
                elif [ "$before" = "$after" ]; then
                    label="${C_DIM}up-to-date${C_RESET}"
                else
                    label="${C_GREEN}updated${C_RESET}"
                fi
                status=0
            else
                label="${C_RED}pull failed${C_RESET}"
                status=1
            fi
        elif [ -e "$dir" ]; then
            label="${C_YELLOW}skipped (not a git repo)${C_RESET}"
            output=""
            status=0
        else
            case "$dir" in
                */*) mkdir -p "${dir%/*}" ;;
            esac
            attempt=1
            status=1
            while [ "$attempt" -le "$clone_retries" ]; do
                if output=$(gh repo clone "$nameWithOwner" "$dir" -- --quiet 2>&1); then
                    status=0
                    break
                fi
                if [ "$attempt" -lt "$clone_retries" ]; then
                    printf 'retrying clone (%s/%s) %s\n' "$attempt" "$clone_retries" "$nameWithOwner" >&2
                fi
                attempt=$((attempt + 1))
            done

            if [ "$status" -eq 0 ]; then
                label="${C_BLUE}cloned${C_RESET}"
            else
                label="${C_RED}clone failed${C_RESET}"
            fi
        fi

        if [ "$status" -eq 0 ]; then
            _clone_configure_repo "$nameWithOwner" "$dir" personal
        fi

        printf '%-22b %s\n' "$label" "$nameWithOwner"
        if [ -n "$output" ] && [ "$status" -ne 0 ]; then
            printf '%s\n' "$output" | sed 's/^/    /'
        fi
        return "$status"
    }
    # Each repository runs in its own bash (xargs below), which sees only exported functions:
    # process_repo calls the others.
    export -f _clone_repo_subdir _clone_repo_dir _clone_repo_prune_blocker _clone_configure_repo process_repo
    export C_RESET C_GREEN C_BLUE C_YELLOW C_RED C_DIM clone_retries core_only dry_run

    gh repo list "$orgname" --limit 1000 --json nameWithOwner,repositoryTopics \
        -q '.[] | "\(.nameWithOwner)|\((.repositoryTopics // []) | map(.name) | join(","))"' \
        | xargs -P "$max_jobs" -I {} bash -c 'process_repo "$@"' _ {}
)

# Clone every repository that a GitHub team you belong to can access, or fast-forward the ones
# already present. With no team it lists yours and asks for a number.
clone-team() (
    team=""
    dest="."
    while [ $# -gt 0 ]; do
        case "$1" in
            -h|--help)
                cat <<'EOF'
clone-team: clone every repository a GitHub team you belong to can access.

Usage: clone-team [ORG/TEAM [DEST]]
  clone-team                       # pick a team interactively, clone into .
  clone-team org/team-slug         # clone that team's repos into .
  clone-team org/team-slug ~/src   # clone into ~/src

Mirrors the PowerShell Clone-GitHubTeamRepos (WinDotfiles my_git.psm1).
Existing git checkouts are fast-forward updated; others are cloned. Empty
checkouts with no remote branches are skipped until a branch is pushed.
Requires the GitHub CLI (gh) authenticated with the read:org scope.

After each successful clone or pull, configures core.hooksPath when .githooks/
exists and sets repo-local commit identity:
  cuberhaus/*  -> cuberhaus / polcg10@gmail.com
  other orgs   -> CLONE_TEAM_WORK_GIT_NAME / CLONE_TEAM_WORK_GIT_EMAIL
                (defaults: Pol Casacuberta Gil / pcasacubertagil@deloitte.es)
Per-org overrides: CLONE_GIT_IDENTITY_<ORG>_NAME and _EMAIL (ORG uppercased).

team=""
EOF
                exit 0
                ;;
            -*)
                printf 'clone-team: unknown option: %s (try clone-team --help)\n' "$1" >&2
                exit 2
                ;;
            *)
                if [ -z "$team" ]; then team="$1"; else dest="$1"; fi
                shift
                ;;
        esac
    done

    if ! command -v gh >/dev/null 2>&1; then
        echo "error: gh (GitHub CLI) is not installed. See https://cli.github.com/" >&2
        exit 1
    fi
    set -uo pipefail


    if [ -t 1 ]; then
        green=$'\033[32m'; yellow=$'\033[33m'; red=$'\033[31m'; cyan=$'\033[36m'; dim=$'\033[2m'; reset=$'\033[0m'
    else
        green=''; yellow=''; red=''; cyan=''; dim=''; reset=''
    fi

    org=""
    slug=""
    if [ -n "$team" ]; then
        if [[ "$team" != */* || "$team" == */*/* ]]; then
            echo "${red}error:${reset} team must be in 'org/team-slug' form, e.g. myorg/backend." >&2
            exit 1
        fi
        org="${team%%/*}"
        slug="${team#*/}"
    else
        echo "${cyan}Fetching your GitHub teams...${reset}"
        teams=()
        while IFS= read -r line; do
            teams+=("$line")
        done < <(gh api --paginate /user/teams \
            --jq '.[] | "\(.organization.login)/\(.slug)"' 2>/dev/null)
        if [ "${#teams[@]}" -eq 0 ]; then
            echo "${yellow}You are not a member of any GitHub teams (or gh is not authed with read:org).${reset}" >&2
            exit 0
        fi
        echo
        for i in "${!teams[@]}"; do
            printf '  [%d] %s\n' "$((i + 1))" "${teams[$i]}"
        done
        echo
        read -rp "Select a team by number (or 'q' to quit): " choice
        case "$choice" in
            q|Q|"") exit 0 ;;
            *[!0-9]*)
                echo "${red}error:${reset} invalid selection." >&2
                exit 1
                ;;
        esac
        idx=$((10#$choice - 1))
        if [ "$idx" -lt 0 ] || [ "$idx" -ge "${#teams[@]}" ]; then
            echo "${red}error:${reset} invalid selection." >&2
            exit 1
        fi
        org="${teams[$idx]%%/*}"
        slug="${teams[$idx]#*/}"
    fi

    echo "${cyan}Fetching repositories for $org/$slug...${reset}"
    repos=()
    while IFS= read -r line; do
        repos+=("$line")
    done < <(gh api --paginate "/orgs/$org/teams/$slug/repos" \
        --jq '.[].full_name' 2>/dev/null)
    if [ "${#repos[@]}" -eq 0 ]; then
        echo "${yellow}No repositories found for $org/$slug (or you lack access).${reset}" >&2
        exit 0
    fi

    mkdir -p "$dest" || { echo "${red}error:${reset} could not create $dest" >&2; exit 1; }
    target=$(cd "$dest" && pwd) || exit 1

    echo "${cyan}Syncing ${#repos[@]} repo(s) into $target${reset}"
    cd "$target" || exit 1
    for full in "${repos[@]}"; do
        name="${full##*/}"
        dir="$(_clone_repo_dir "$full")"

        if [ -d "$dir/.git" ]; then
            output=""
            # A quiet pull prints nothing even when it moves HEAD, so compare HEAD instead.
            before=$(git -C "$dir" rev-parse --verify HEAD 2>/dev/null)
            if output=$(git -C "$dir" pull --ff-only --quiet 2>&1); then
                after=$(git -C "$dir" rev-parse --verify HEAD 2>/dev/null)
                if [ "$before" = "$after" ]; then
                    printf '  %s%s%s   %s\n' "$dim" "up-to-date" "$reset" "$full"
                else
                    printf '  %s%s%s   %s\n' "$green" "updated" "$reset" "$full"
                fi
            elif [ -z "$before" ] && (
                branch=$(git -C "$dir" symbolic-ref --quiet --short HEAD) &&
                    remote=$(git -C "$dir" config --get "branch.$branch.remote") || exit 1
                status=0
                git -C "$dir" ls-remote --exit-code --heads -- "$remote" >/dev/null 2>&1 || status=$?
                [ "$status" -eq 2 ]
            ); then
                printf '  %s%s%s   %s (no remote branches)\n' "$yellow" "skip" "$reset" "$full"
            else
                printf '  %s%s%s   %s\n' "$red" "pull failed" "$reset" "$full"
                if [ -n "$output" ]; then
                    printf '%s\n' "$output" | sed 's/^/    /'
                fi
            fi
            _clone_configure_repo "$full" "$dir" team
            continue
        fi

        if [ -e "$dir" ]; then
            printf '  %s%s%s   %s (exists, not a git repo)\n' "$yellow" "skip" "$reset" "$full"
            continue
        fi

        printf '  %s%s%s  %s\n' "$green" "clone" "$reset" "$full"
        if gh repo clone "$full" "$dir" -- --quiet; then
            _clone_configure_repo "$full" "$dir" team
        else
            printf '  %s%s%s   %s\n' "$red" "clone failed" "$reset" "$full" >&2
        fi
    done
)

###############################################################
# => Git across repositories (git-recurse, git-ahead, git-clean-branches)
###############################################################

# Self-contained versions of the git-recurse, git-ahead and git-clean-branches scripts in
# .local/scripts/bin, for a machine that has only this file: gr, gah, gclean and status below call
# them. Same options, environment variables, output and exit codes as the scripts, except that
# git-recurse has no -k (it adds the ssh key of one Mac). They stay above the aliases like the
# clone commands do, and put `command` in front of grep, mv and rm, which the aliases below change
# (-i, -v, -I) and which Bash would otherwise build into a function that is defined again when this
# file is sourced a second time.
# Bash 3.2 (macOS) is enough. tests/test_mini_bashrc.sh runs tests/test_git_recurse.sh against
# git-recurse here and compares git-ahead with its script, so the copies cannot drift unnoticed.

git-ahead() (
    set -uo pipefail

    depth=4
    fetch=1
    verbose=0
    root="."

    while [ $# -gt 0 ]; do
        case "$1" in
            -n|--no-fetch) fetch=0; shift ;;
            --depth)       depth="$2"; shift 2 ;;
            -v|--verbose)  verbose=1; shift ;;
            -h|--help)
                cat <<'EOF'
git-ahead: scan all git repos under a directory, fetch all remotes, and
report any remote branch that has commits ahead of remote main/master.

Usage:
  git-ahead [dir]            # scan dir (default: .), fetching all remotes
  git-ahead -n|--no-fetch    # skip fetch (use cached refs)
  git-ahead --depth N        # max search depth for repos (default: 4)

Output per repo: only branches that are ahead of the base. Silent for clean
repos unless --verbose. Exit code is non-zero only on fatal error.
EOF
                exit 0
                ;;
            -*)
                echo "Unknown option: $1" >&2
                exit 2
                ;;
            *) root="$1"; shift ;;
        esac
    done

    if [ ! -d "$root" ]; then
        echo "Not a directory: $root" >&2
        exit 1
    fi

    green=$'\033[32m'
    yellow=$'\033[33m'
    red=$'\033[31m'
    dim=$'\033[2m'
    bold=$'\033[1m'
    reset=$'\033[0m'

    # Pick the "main" ref to compare branches against.
    # Prefers symbolic origin/HEAD, then origin/main, then origin/master, else "".
    detect_base() {
        local base
        base=$(git symbolic-ref -q refs/remotes/origin/HEAD 2>/dev/null) || true
        if [ -n "$base" ]; then
            echo "${base#refs/remotes/}"
            return
        fi
        if git rev-parse --verify --quiet origin/main >/dev/null; then
            echo "origin/main"; return
        fi
        if git rev-parse --verify --quiet origin/master >/dev/null; then
            echo "origin/master"; return
        fi
        echo ""
    }

    scan_repo() {
        local repo="$1" fetch_ok="$2"
        local rel="${repo#"$root"/}"
        [ "$rel" = "$repo" ] && rel="$repo"

        if [ "$fetch_ok" -eq 0 ]; then
            printf "%s✗%s %s %s(fetch failed)%s\n" "$red" "$reset" "$rel" "$dim" "$reset"
            return
        fi

        local base
        base=$(cd "$repo" && detect_base)
        if [ -z "$base" ]; then
            if [ "$verbose" -eq 1 ]; then
                printf "%s•%s %s %s(no origin/main or origin/master)%s\n" \
                    "$dim" "$reset" "$rel" "$dim" "$reset"
            fi
            return
        fi

        # Iterate every remote branch except the base itself, count commits ahead.
        local report=""
        while IFS= read -r ref; do
            [ "$ref" = "$base" ] && continue
            # Skip remote HEAD pointers like origin/HEAD
            case "$ref" in */HEAD) continue ;; esac
            local ahead
            ahead=$(git -C "$repo" rev-list --count "$base..$ref" 2>/dev/null) || continue
            if [ "$ahead" -gt 0 ]; then
                report+=$(printf "    %s↑ %3d%s  %s\n" "$yellow" "$ahead" "$reset" "$ref")
                report+=$'\n'
            fi
        done < <(git -C "$repo" for-each-ref --format='%(refname:short)' refs/remotes/)

        if [ -n "$report" ]; then
            printf "%s%s%s %s(base: %s)%s\n" "$bold" "$rel" "$reset" "$dim" "$base" "$reset"
            printf "%s" "$report"
        elif [ "$verbose" -eq 1 ]; then
            printf "%s✓%s %s %s(base: %s, all remotes merged)%s\n" \
                "$green" "$reset" "$rel" "$dim" "$base" "$reset"
        fi
    }

    # Find every git repo under root, capped at $depth, skipping nested .git dirs
    # inside other repos (find prunes by not descending into already-found .git dirs).
    repos=()
    while IFS= read -r line; do
        repos+=("$line")
    done < <(
        find "$root" -maxdepth "$depth" -type d -name .git -prune 2>/dev/null \
            | sed 's|/\.git$||' | sort
    )

    if [ ${#repos[@]} -eq 0 ]; then
        echo "No git repos found under $root (depth $depth)."
        exit 0
    fi

    [ "$verbose" -eq 1 ] && echo "Scanning ${#repos[@]} repos..."

    pids=()
    if [ "$fetch" -eq 1 ]; then
        for r in "${repos[@]}"; do
            git -C "$r" fetch --all --prune --quiet 2>/dev/null &
            pids+=($!)
        done
    fi

    i=0
    while [ "$i" -lt ${#repos[@]} ]; do
        fetch_ok=1
        if [ "$fetch" -eq 1 ]; then
            wait "${pids[$i]}" || fetch_ok=0
        fi
        scan_repo "${repos[$i]}" "$fetch_ok"
        i=$((i + 1))
    done
)

git-clean-branches() (
    set -uo pipefail

    depth=4
    fetch=1
    dry_run=0
    root="."

    while [ $# -gt 0 ]; do
        case "$1" in
            -n|--dry-run)  dry_run=1; shift ;;
            --no-fetch)    fetch=0; shift ;;
            --depth)
                if [ $# -lt 2 ]; then
                    echo "--depth requires a numeric argument" >&2
                    exit 2
                fi
                depth="$2"
                shift 2
                ;;
            -h|--help)
                cat <<'EOF'
git-clean-branches: scan all git repos under a directory and delete local
branches that have no remote tracking branch and no commits ahead of the
default branch.

Usage:
  git-clean-branches [dir]           # clean stale branches (default: .)
  git-clean-branches -n|--dry-run    # preview what would be deleted
  git-clean-branches --no-fetch      # skip fetch (use cached refs)
  git-clean-branches --depth N       # max search depth for repos (default: 4)

Only uses `git branch -d` (safe delete) — refuses to delete unmerged work.
EOF
                exit 0
                ;;
            -*)
                echo "Unknown option: $1" >&2
                exit 2
                ;;
            *) root="$1"; shift ;;
        esac
    done

    if [ ! -d "$root" ]; then
        echo "Not a directory: $root" >&2
        exit 1
    fi

    green=$'\033[32m'
    yellow=$'\033[33m'
    red=$'\033[31m'
    dim=$'\033[2m'
    bold=$'\033[1m'
    cyan=$'\033[36m'
    reset=$'\033[0m'

    if [ "$dry_run" -eq 1 ]; then
        mode="DRY RUN"
    else
        mode="CLEAN"
    fi

    # Pick the default branch for a repo.
    detect_default() {
        local default
        default=$(git symbolic-ref -q refs/remotes/origin/HEAD 2>/dev/null) || true
        if [ -n "$default" ]; then
            echo "${default#refs/remotes/origin/}"
            return
        fi
        if git rev-parse --verify --quiet origin/main >/dev/null 2>&1; then
            echo "main"; return
        fi
        if git rev-parse --verify --quiet origin/master >/dev/null 2>&1; then
            echo "master"; return
        fi
        echo ""
    }

    scan_repo() {
        local repo="$1"
        local rel="${repo#"$root"/}"
        [ "$rel" = "$repo" ] && rel=$(basename "$repo")

        if [ "$fetch" -eq 1 ]; then
            git -C "$repo" fetch --all --prune --quiet 2>/dev/null || true
        fi

        local default
        default=$(cd "$repo" && detect_default)
        if [ -z "$default" ]; then
            return
        fi

        local current
        current=$(git -C "$repo" rev-parse --abbrev-ref HEAD 2>/dev/null)

        local printed_header=0
        while IFS= read -r branch; do
            [ -z "$branch" ] && continue
            [ "$branch" = "$current" ] && continue
            [ "$branch" = "$default" ] && continue

            # Skip if remote tracking branch exists
            if git -C "$repo" rev-parse --verify --quiet "origin/$branch" >/dev/null 2>&1; then
                continue
            fi

            # Check commits ahead of default
            local ahead
            if ! ahead=$(git -C "$repo" rev-list --count "$default..$branch" 2>/dev/null); then
                ahead=$(git -C "$repo" rev-list --count "origin/$default..$branch" 2>/dev/null) || continue
            fi

            if [ "$ahead" = "0" ]; then
                if [ "$printed_header" -eq 0 ]; then
                    printf "%s%s%s %s(default: %s, current: %s)%s\n" \
                        "$bold" "$rel" "$reset" "$dim" "$default" "$current" "$reset"
                    printed_header=1
                fi
                if [ "$dry_run" -eq 1 ]; then
                    printf "    %swould delete: %s%s\n" "$yellow" "$branch" "$reset"
                    ((total_deleted++)) || true
                elif git -C "$repo" branch -d "$branch" >/dev/null 2>&1; then
                    printf "    %sdeleted: %s%s\n" "$red" "$branch" "$reset"
                    ((total_deleted++)) || true
                else
                    printf "    %sskipped (unmerged): %s%s\n" "$yellow" "$branch" "$reset"
                fi
            fi
        done < <(git -C "$repo" for-each-ref --format='%(refname:short)' refs/heads/ 2>/dev/null)
    }

    repos=()
    while IFS= read -r line; do
        repos+=("$line")
    done < <(
        find "$root" -maxdepth "$depth" -type d -name .git -prune 2>/dev/null \
            | sed 's|/\.git$||' | sort
    )

    if [ ${#repos[@]} -eq 0 ]; then
        echo "No git repos found under $root (depth $depth)."
        exit 0
    fi

    printf "%s[%s] Scanning %d repos...%s\n" "$dim" "$mode" "${#repos[@]}" "$reset"

    total_deleted=0
    for r in "${repos[@]}"; do
        scan_repo "$r"
    done

    if [ "$total_deleted" -eq 0 ]; then
        printf "%sNo stale branches found.%s\n" "$green" "$reset"
    else
        printf "\n%s%s: %d branch(es) across %d repos.%s\n" \
            "$cyan" "$mode" "$total_deleted" "${#repos[@]}" "$reset"
    fi
)

git-recurse() (
    DEFAULT_DEPTH=3
    DEFAULT_JOBS=0
    DEFAULT_RETRIES=2
    DEFAULT_TIMEOUT=12

    TIMEOUT_BIN=""
    if command -v timeout >/dev/null 2>&1; then
        TIMEOUT_BIN="timeout"
    elif command -v gtimeout >/dev/null 2>&1; then
        TIMEOUT_BIN="gtimeout"
    fi


    function is_transient_error() {
        local file="$1"
        local status="${2:-0}"

        if [[ "$status" -eq 124 || "$status" -eq 137 ]]; then
            return 0
        fi

        command grep -qiE "gnutls|handshake failed|connection.*terminated|connection.*reset|connection.*refused|could not resolve|timed out|operation timed out|unable to access|index\.lock|\.lock|the remote end hung up unexpectedly|rpc failed|502 bad gateway|503 service|504 gateway|429 too many" "$file" 2>/dev/null
    }

    function run_repo_with_retry() {
        local dir="$1"
        local outfile="$2"
        local cmd="$3"
        local max_retries="$4"
        local timeout_sec="$5"
        # none | pull (record HEAD around the command) | status (capture a porcelain probe)
        local summary_mode="${6:-none}"
        local attempt=0
        local status=0
        local head_before=""
        local head_after=""

        if [[ "$summary_mode" == pull ]]; then
            head_before=$(git -C "$dir" rev-parse HEAD 2>/dev/null || true)
        fi

        while true; do
            ((attempt++))
            local temp_attempt="${outfile}.attempt"

            if [[ -n "$TIMEOUT_BIN" && "$timeout_sec" -gt 0 ]]; then
                (
                    cd "$dir" 2>/dev/null || exit 1
                    "$TIMEOUT_BIN" -k 3s "${timeout_sec}s" bash -c "$cmd"
                ) > "$temp_attempt" 2>&1
                status=$?
            else
                (
                    cd "$dir" 2>/dev/null || exit 1
                    bash -c "$cmd"
                ) > "$temp_attempt" 2>&1
                status=$?
            fi

            if [[ $status -eq 0 ]]; then
                if [[ "$summary_mode" == pull && -n "$head_before" ]]; then
                    head_after=$(git -C "$dir" rev-parse HEAD 2>/dev/null || true)
                    if [[ -n "$head_after" && "$head_before" != "$head_after" ]]; then
                        printf "%s\n%s\n" "$head_before" "$head_after" > "${outfile}.head"
                    fi
                fi
                if (( attempt > 1 )); then
                    printf "[retry %d/%d succeeded]\n" "$((attempt - 1))" "$max_retries" > "$outfile"
                    cat "$temp_attempt" >> "$outfile"
                else
                    command mv "$temp_attempt" "$outfile"
                fi
                command rm -f "$temp_attempt"
                if [[ "$summary_mode" == status ]]; then
                    # Without its state this repository would be silently missing
                    # from the summary and could be reported as clean, so a failure
                    # here fails the repository, with the reason in its output.
                    summarize_repo_status "$dir" "$outfile" "$timeout_sec" || {
                        status=$?
                        printf 'git-recurse: could not read the repository state for the summary (exit %d)\n' "$status" >> "$outfile"
                        return "$status"
                    }
                fi
                return 0
            fi

            if [[ $status -eq 124 || $status -eq 137 ]]; then
                printf "Operation timed out after %ds (stalled connection killed)\n" "$timeout_sec" >> "$temp_attempt"
            fi

            if (( attempt > max_retries )) || ! is_transient_error "$temp_attempt" "$status"; then
                if (( attempt > 1 )); then
                    printf "[failed after %d retries]\n" "$((attempt - 1))" > "$outfile"
                    cat "$temp_attempt" >> "$outfile"
                else
                    command mv "$temp_attempt" "$outfile"
                fi
                command rm -f "$temp_attempt"
                return "$status"
            fi

            sleep "$attempt"
            command rm -f "$temp_attempt"
        done
    }

    function extract_pull_summary() {
        local dir="$1"
        local outfile="$2"
        local head_file="${outfile}.head"
        local summary=""

        summary=$(command grep -E '^[[:space:]]*[0-9]+ files? changed' "$outfile" 2>/dev/null | tail -n 1 | sed -e 's/^[[:space:]]*//' -e 's/[[:space:]]*$//')
        if [[ -n "$summary" ]]; then
            printf "%s\n" "$summary"
            return 0
        fi

        if [[ -f "$head_file" ]]; then
            local hb ha shortstat
            hb=$(sed -n '1p' "$head_file")
            ha=$(sed -n '2p' "$head_file")
            if [[ -n "$hb" && -n "$ha" && "$hb" != "$ha" ]]; then
                shortstat=$(git -C "$dir" diff --shortstat "$hb" "$ha" 2>/dev/null | sed -e 's/^[[:space:]]*//' -e 's/[[:space:]]*$//')
                if [[ -n "$shortstat" ]]; then
                    printf "%s\n" "$shortstat"
                else
                    printf "updated (%s..%s)\n" "${hb:0:7}" "${ha:0:7}"
                fi
                return 0
            fi
        fi

        if command grep -qiE 'already up[- ]to[- ]date|current branch .* is up to date' "$outfile" 2>/dev/null; then
            return 1
        fi

        local update_line
        update_line=$(command grep -E 'Updating [0-9a-f]+\.\.[0-9a-f]+|Fast-forward|Successfully rebased and updated|Merge made by' "$outfile" 2>/dev/null | head -n 1 | sed -e 's/^[[:space:]]*//' -e 's/[[:space:]]*$//')
        if [[ -n "$update_line" ]]; then
            printf "%s\n" "$update_line"
            return 0
        fi

        return 1
    }

    # Capture `git status --porcelain --branch` for the status summary. The text of
    # the user's own command cannot be summarised reliably (it is localized and may
    # be --short), while the porcelain format is stable across git versions, locales
    # and status.* settings. GIT_OPTIONAL_LOCKS=0 keeps this read-only probe from
    # taking the index lock, which another git process may be holding.
    function capture_status_probe() {
        local dir="$1"
        local probe_file="$2"
        local timeout_sec="$3"

        if [[ -n "$TIMEOUT_BIN" && "$timeout_sec" -gt 0 ]]; then
            GIT_OPTIONAL_LOCKS=0 "$TIMEOUT_BIN" -k 3s "${timeout_sec}s" \
                git -C "$dir" status --porcelain --branch > "$probe_file" 2>/dev/null
        else
            GIT_OPTIONAL_LOCKS=0 git -C "$dir" status --porcelain --branch > "$probe_file" 2>/dev/null
        fi
    }

    # Describe what differs in a repository from its porcelain probe, for example
    # "2 modified, 1 untracked, ahead 1". A path that is both staged and modified
    # counts in each of those. Print nothing and return 1 when the working tree is
    # clean and the branch is neither ahead of nor behind its upstream.
    function describe_status() {
        local probe_file="$1"
        local line x y part description=""
        local conflicted=0 staged=0 modified=0 untracked=0 ahead=0 behind=0
        local ahead_re='ahead ([0-9]+)' behind_re='behind ([0-9]+)'
        local parts=()

        # A redirect that fails in front of the loop below would look like an empty
        # (clean) probe, so a file that cannot be read is its own failure (2).
        [[ -r "$probe_file" ]] || return 2

        # Plain shell on purpose: every repository runs at once, so a program
        # started per repository (awk, grep) measurably lengthens the whole run.
        while IFS= read -r line || [[ -n "$line" ]]; do
            case "$line" in
            '## '*)
                [[ "$line" =~ $ahead_re ]] && ahead="${BASH_REMATCH[1]}"
                [[ "$line" =~ $behind_re ]] && behind="${BASH_REMATCH[1]}"
                ;;
            '?? '*)
                ((untracked++))
                ;;
            '!! '*) ;;
            ???*)
                x="${line:0:1}"
                y="${line:1:1}"
                if [[ "$x" == U || "$y" == U || "$x$y" == AA || "$x$y" == DD ]]; then
                    ((conflicted++))
                else
                    [[ "$x" != " " ]] && ((staged++))
                    [[ "$y" != " " ]] && ((modified++))
                fi
                ;;
            esac
        done < "$probe_file"

        (( conflicted > 0 )) && parts+=("$conflicted conflicted")
        (( staged > 0 )) && parts+=("$staged staged")
        (( modified > 0 )) && parts+=("$modified modified")
        (( untracked > 0 )) && parts+=("$untracked untracked")
        (( ahead > 0 )) && parts+=("ahead $ahead")
        (( behind > 0 )) && parts+=("behind $behind")

        (( ${#parts[@]} > 0 )) || return 1
        for part in "${parts[@]}"; do
            description+="${description:+, }$part"
        done
        printf '%s\n' "$description"
    }

    # Probe a repository and write its description to "<outfile>.summary" (empty
    # when it is clean). This runs inside the per-repository job, so the work is
    # parallel instead of a step of the main loop. Returns non-zero when the state
    # could not be read or parsed: describe_status uses 1 for "clean", so any other
    # failure is a real one and must not be taken for a clean repository.
    function summarize_repo_status() {
        local dir="$1"
        local outfile="$2"
        local timeout_sec="$3"
        local rc=0

        capture_status_probe "$dir" "${outfile}.porcelain" "$timeout_sec" || rc=$?
        if (( rc == 0 )); then
            describe_status "${outfile}.porcelain" > "${outfile}.summary" || rc=$?
            if (( rc == 1 )); then
                rc=0
            fi
        fi
        return "$rc"
    }

    # Print the one-line summary of a finished repository for the given summary mode
    # (pull or status), or return 1 when it has nothing to report.
    function extract_repo_summary() {
        local mode="$1"
        local dir="$2"
        local outfile="$3"
        local line

        case "$mode" in
        pull) extract_pull_summary "$dir" "$outfile" ;;
        status)
            # Already worked out by summarize_repo_status; an empty file means clean.
            IFS= read -r line < "${outfile}.summary" || return 1
            printf '%s\n' "$line"
            ;;
        *) return 1 ;;
        esac
    }

    function git_recursive() {
        local cmd="$1"
        local depth="${2:-$DEFAULT_DEPTH}"
        local parallel="${3:-true}"
        local max_jobs="${4:-$DEFAULT_JOBS}"
        local max_retries="${5:-$DEFAULT_RETRIES}"
        local timeout_sec="${6:-$DEFAULT_TIMEOUT}"
        local summary_mode="${7:-none}"

        local blue="" green="" yellow="" red="" normal="" dim=""
        if command -v tput >/dev/null 2>&1; then
            blue=$(tput setaf 4 2>/dev/null || true)
            green=$(tput setaf 2 2>/dev/null || true)
            yellow=$(tput setaf 3 2>/dev/null || true)
            red=$(tput setaf 1 2>/dev/null || true)
            normal=$(tput sgr0 2>/dev/null || true)
            dim=$(tput dim 2>/dev/null || true)
        fi

        echo "${blue}depth: $depth ${normal}"
        if [[ $depth -eq 1 ]]; then
            printf "${blue}Executing \"%s\" in %s ${normal}\n" "$cmd" "$(pwd)"
            bash -c "$cmd"
            return
        fi

        local dirs=()
        while IFS= read -r -d '' dir; do
            dirs+=("${dir%.git}")
        done < <(find . -maxdepth "$depth" -type d -name .git -print0 2>/dev/null)

        if [[ ${#dirs[@]} -eq 0 ]]; then
            echo "${red}No git repositories found${normal}"
            return
        fi

        local total=${#dirs[@]}
        local width=${#total}
        local failures=0
        # Repositories the summary lists (updated by a pull, or with changes for
        # status) and what to say about each.
        local summary_repos=()
        local summary_details=()
        local failed_repos=()
        local failed_statuses=()

        if [[ "$parallel" == true ]]; then
            local tmpdir
            tmpdir=$(mktemp -d)
            local pipe="$tmpdir/completion.fifo"
            mkfifo "$pipe"
            exec 3<>"$pipe"
            command rm -f "$pipe"

            cleanup() {
                exec 3>&- 2>/dev/null
                exec 3<&- 2>/dev/null
                command rm -rf "$tmpdir" 2>/dev/null
                local pids
                pids=$(jobs -p 2>/dev/null)
                if [[ -n "$pids" ]]; then
                    local pid_list=()
                    read -r -a pid_list <<< "$pids"
                    kill "${pid_list[@]}" 2>/dev/null
                fi
            }
            trap cleanup EXIT INT TERM

            local jobs=$max_jobs
            if (( jobs <= 0 || jobs > total )); then
                jobs=$total
                printf "${blue}Launching \"%s\" in %d repo(s) in parallel...${normal}\n" "$cmd" "$total"
            else
                printf "${blue}Launching \"%s\" in %d repo(s) in parallel (concurrency: %d)...${normal}\n" "$cmd" "$total" "$jobs"
            fi

            launch_job() {
                local i="$1"
                local dir="${dirs[$i]}"
                local outfile="$tmpdir/$i.out"
                local statusfile="$tmpdir/$i.status"

                (
                    trap 'echo "$i" >&3 2>/dev/null' EXIT
                    run_repo_with_retry "$dir" "$outfile" "$cmd" "$max_retries" "$timeout_sec" "$summary_mode"
                    echo $? > "$statusfile"
                ) &
            }

            local next_to_launch=0
            local running=0
            local completed=0

            while (( next_to_launch < total && running < jobs )); do
                launch_job "$next_to_launch"
                ((next_to_launch++))
                ((running++))
            done

            while (( completed < total )); do
                local idx
                if ! read -r idx <&3; then
                    break
                fi
                ((completed++))
                ((running--))

                local dir="${dirs[$idx]}"
                local outfile="$tmpdir/$idx.out"
                local statusfile="$tmpdir/$idx.status"
                local status=1

                if [[ -f "$statusfile" ]]; then
                    status=$(cat "$statusfile")
                fi

                if [[ $status -eq 0 ]]; then
                    printf "[%*d/%d] ${green}✓ %s${normal}\n" "$width" "$completed" "$total" "$dir"
                    if [[ "$summary_mode" != none ]]; then
                        local summary
                        if summary=$(extract_repo_summary "$summary_mode" "$dir" "$outfile"); then
                            printf "%s\n" "$summary" > "$tmpdir/$idx.updated"
                        fi
                    fi
                else
                    printf "[%*d/%d] ${red}✗ %s (exit %d)${normal}\n" "$width" "$completed" "$total" "$dir" "$status"
                    ((failures++)) || true
                fi

                # Print captured logs indented under the status line so
                # output is grouped per-repo instead of arriving asynchronously.
                if [[ -s "$outfile" ]]; then
                    sed 's/^/    /' "$outfile"
                else
                    printf "    %s(no output)%s\n" "$dim" "$normal"
                fi

                if (( next_to_launch < total )); then
                    launch_job "$next_to_launch"
                    ((next_to_launch++))
                    ((running++))
                fi
            done

            wait
            exec 3>&- 2>/dev/null
            exec 3<&- 2>/dev/null

            local i
            for (( i=0; i < total; i++ )); do
                local r_dir="${dirs[$i]}"
                local r_statusfile="$tmpdir/$i.status"
                local r_updatedfile="$tmpdir/$i.updated"
                local r_status=0
                [[ -f "$r_statusfile" ]] && r_status=$(cat "$r_statusfile")

                if [[ -f "$r_updatedfile" ]]; then
                    summary_repos+=("$r_dir")
                    summary_details+=("$(cat "$r_updatedfile")")
                fi
                if [[ "$r_status" -ne 0 ]]; then
                    failed_repos+=("$r_dir")
                    failed_statuses+=("$r_status")
                fi
            done

            command rm -rf "$tmpdir"
            trap - EXIT INT TERM
        else
            local completed=0
            for dir in "${dirs[@]}"; do
                ((completed++))
                local tmp_out
                tmp_out=$(mktemp)
                run_repo_with_retry "$dir" "$tmp_out" "$cmd" "$max_retries" "$timeout_sec" "$summary_mode"
                local seq_status=$?

                if [[ $seq_status -eq 0 ]]; then
                    printf "[%*d/%d] ${green}✓ %s${normal}\n" "$width" "$completed" "$total" "$dir"
                    if [[ "$summary_mode" != none ]]; then
                        local summary
                        if summary=$(extract_repo_summary "$summary_mode" "$dir" "$tmp_out"); then
                            summary_repos+=("$dir")
                            summary_details+=("$summary")
                        fi
                    fi
                else
                    printf "[%*d/%d] ${red}✗ %s (exit %d)${normal}\n" "$width" "$completed" "$total" "$dir" "$seq_status"
                    ((failures++)) || true
                    failed_repos+=("$dir")
                    failed_statuses+=("$seq_status")
                fi

                if [[ -s "$tmp_out" ]]; then
                    sed 's/^/    /' "$tmp_out"
                else
                    printf "    %s(no output)%s\n" "$dim" "$normal"
                fi
                command rm -f "$tmp_out" "${tmp_out}.head" "${tmp_out}.porcelain" "${tmp_out}.summary"
            done
        fi

        printf "\n${blue}Done: %d ok, %d failed (of %d)${normal}\n" \
            "$(( total - failures ))" "$failures" "$total"

        if [[ "$summary_mode" != none ]]; then
            local heading found_color all_quiet none_found
            if [[ "$summary_mode" == status ]]; then
                heading="Repositories with changes"
                found_color="$yellow"
                all_quiet="All repositories clean."
                none_found="No repositories with changes."
            else
                heading="Updated repositories"
                found_color="$green"
                all_quiet="All repositories up to date."
                none_found="No repositories updated."
            fi

            if (( ${#summary_repos[@]} > 0 )); then
                printf "\n%s%s (%d):%s\n" "$found_color" "$heading" "${#summary_repos[@]}" "$normal"
                local j
                for (( j=0; j < ${#summary_repos[@]}; j++ )); do
                    printf "  %s%s%s: %s\n" "$found_color" "${summary_repos[j]}" "$normal" "${summary_details[j]}"
                done
            elif (( failures == 0 )); then
                printf '\n%s%s%s\n' "$dim" "$all_quiet" "$normal"
            else
                printf '\n%s%s%s\n' "$dim" "$none_found" "$normal"
            fi
        fi

        if (( failures > 0 )); then
            printf "\n${red}Failed repositories (%d):${normal}\n" "$failures"
            local k
            for (( k=0; k < ${#failed_repos[@]}; k++ )); do
                printf "  ${red}%s${normal} (exit %d)\n" "${failed_repos[k]}" "${failed_statuses[k]}"
            done
            return 1
        fi
    }

    usage() {
        echo "git-recurse - Run a git command in all repositories under the current directory"
        echo ""
        echo "Usage: git-recurse [options] <command> [args...]"
        echo ""
        echo "The command and its args are passed as positional arguments. Examples:"
        echo "  git-recurse git status"
        echo "  git-recurse git pull"
        echo "  git-recurse -j 6 git fetch"
        echo "  git-recurse -s git status"
        echo ""
        echo "Options:"
        echo "  -h, --help      Show this help"
        echo "  -p              Run in parallel (default)"
        echo "  -s              Run sequentially"
        echo "  -j <jobs>       Max concurrent jobs in parallel mode (0 = all at once, default: $DEFAULT_JOBS, env: GIT_RECURSE_JOBS)"
        echo "  -r <retries>    Max retries on transient network/TLS failures (default: $DEFAULT_RETRIES, env: GIT_RECURSE_RETRIES)"
        echo "  -t <seconds>    Timeout per repository in seconds (0 = disabled, default: $DEFAULT_TIMEOUT, env: GIT_RECURSE_TIMEOUT)"
        echo "  -d <depth>      Max depth to search for .git dirs (default: $DEFAULT_DEPTH)"
        echo "  -S              Show a summary: the repositories a pull updated, or the ones with changes"
        echo "                  for git status (automatic for both; env: GIT_RECURSE_SUMMARY=0 turns it off,"
        echo "                  =1 turns it on for any command)"
    }

    function exit_abnormal() {
        usage
        exit 1
    }

    flag_parallel=true
    flag_summary=""
    depth=$DEFAULT_DEPTH
    max_jobs="${GIT_RECURSE_JOBS:-$DEFAULT_JOBS}"
    max_retries="${GIT_RECURSE_RETRIES:-$DEFAULT_RETRIES}"
    timeout_sec="${GIT_RECURSE_TIMEOUT:-$DEFAULT_TIMEOUT}"

    # getopts reads only one-letter options, so it would reject --help as an illegal option.
    if [[ "${1:-}" == "--help" ]]; then
        usage
        exit 0
    fi

    OPTIND=1
    while getopts ":hpsj:r:d:t:S" options; do
        case "${options}" in
        h)
            usage
            exit 0
            ;;
        p)
            flag_parallel=true
            ;;
        s)
            flag_parallel=false
            ;;
        S)
            flag_summary=true
            ;;
        j)
            max_jobs="${OPTARG}"
            ;;
        r)
            max_retries="${OPTARG}"
            ;;
        d)
            depth="${OPTARG}"
            ;;
        t)
            timeout_sec="${OPTARG}"
            ;;
        :)
            echo "Error: -${OPTARG} requires an argument."
            exit_abnormal
            ;;
        *)
            printf 'git-recurse: illegal option -- %s\n' "${OPTARG}" >&2
            exit_abnormal
            ;;
        esac
    done

    shift $((OPTIND - 1)) || true
    cmd="$*"


    if [[ -z "${cmd// }" ]]; then
        echo "Error: missing command. Pass a command after the options, e.g. git status"
        echo ""
        usage
        exit 1
    fi

    if ! [[ "$max_jobs" =~ ^[0-9]+$ ]]; then
        echo "Error: -j requires a non-negative integer (0 for unlimited)."
        exit 1
    fi

    if ! [[ "$max_retries" =~ ^[0-9]+$ ]]; then
        echo "Error: -r requires a non-negative integer."
        exit 1
    fi

    if ! [[ "$timeout_sec" =~ ^[0-9]+$ ]]; then
        echo "Error: -t requires a non-negative integer (0 for disabled)."
        exit 1
    fi

    if ! [[ "$depth" =~ ^[1-9][0-9]*$ ]]; then
        echo "Error: -d requires a positive integer."
        exit 1
    fi

    # A git status command gets the "repositories with changes" summary; any other
    # command gets the "updated repositories" one, which only a pull has data for.
    is_status_cmd=false
    if [[ "$cmd" =~ ^[[:space:]]*git[[:space:]]+status([[:space:]]|$) ]]; then
        is_status_cmd=true
    fi

    want_summary=false
    if [[ "$flag_summary" == true ]]; then
        want_summary=true
    elif [[ "${GIT_RECURSE_SUMMARY:-auto}" != "0" ]]; then
        if [[ "$is_status_cmd" == true || "$cmd" =~ (^|[[:space:]])pull([[:space:]]|$) || "${GIT_RECURSE_SUMMARY:-auto}" == "1" ]]; then
            want_summary=true
        fi
    fi

    summary_mode=none
    if [[ "$want_summary" == true ]]; then
        if [[ "$is_status_cmd" == true ]]; then
            summary_mode=status
        else
            summary_mode=pull
        fi
    fi

    git_recursive "$cmd" "${depth}" "$flag_parallel" "${max_jobs}" "${max_retries}" "${timeout_sec}" "$summary_mode"
)
# END GENERATED MINI FUNCTIONS

###############################################################
# => Colored man pages
###############################################################

export LESS_TERMCAP_mb=$'\e[1;31m'
export LESS_TERMCAP_md=$'\e[1;34m'
export LESS_TERMCAP_me=$'\e[0m'
export LESS_TERMCAP_se=$'\e[0m'
export LESS_TERMCAP_so=$'\e[1;33m'
export LESS_TERMCAP_ue=$'\e[0m'
export LESS_TERMCAP_us=$'\e[1;32m'

###############################################################
# => Aliases
###############################################################

# Prefer nvim over vim
if command -v nvim &>/dev/null; then
    alias vim="nvim"
    export EDITOR=nvim
    export VISUAL=nvim
fi

# Easier navigation: .., ..., ...., ....., ~ and -
alias ..="cd .."
alias ...="cd ../.."
alias ....="cd ../../.."
alias .....="cd ../../../.."
alias cr='cd $HOME/repos'

## Colorize the grep command output for ease of use (good for log files)##
alias grep='grep -i --color=auto'
alias egrep='egrep -i --color=auto'
alias fgrep='fgrep -i --color=auto'

# adding flags
alias cp="cp -iv"          # confirm before overwriting something
alias mv="mv -iv"
alias rm="rm -vI"
alias mkd="mkdir -pv"
alias df="df -h"          # human-readable sizes
alias free="free -m"      # show sizes in MB

# Clear
alias c="clear"

# Git
alias g="git"
alias gs="git status"
alias gf="git fetch"
alias gl="git pull"
alias ga="git add "
alias gm="git merge"
alias gc="git commit -m "
alias gp="git push"
alias gpf="git push --force-with-lease"
alias gitsync="git submodule sync; git submodule update --init --recursive"
alias gsu="git submodule update --recursive --remote"
alias gr="git-recurse"
alias gah="git-ahead"
alias gclean="git-clean-branches"
## Alternative (makes easier finding out which commits have no message)
alias yolo='git add -A; git commit -m "This is a placeholder"; git push'

# Git functions
alias add-pat="add_pat"
status() { git-recurse "$@" git status; }

# System maintenance
update() {
    if command -v apt-get &>/dev/null; then
        sudo apt-get update && sudo apt-get full-upgrade -y
    elif command -v pacman &>/dev/null; then
        sudo pacman -Syu
    elif command -v brew &>/dev/null; then
        brew update && brew upgrade
    else
        echo "No supported package manager found"
        return 1
    fi
}

updateall() {
    update
    if command -v nvim &>/dev/null; then
        nvim +PlugUpgrade +PlugUpdate +qall 2>/dev/null || true
    fi
}

cleanup() {
    if command -v choco-cleaner &>/dev/null; then
        choco-cleaner
    fi
    if command -v nvim &>/dev/null; then
        nvim +PlugClean +qall 2>/dev/null || true
    fi
    if command -v apt-get &>/dev/null; then
        sudo apt-get autoclean && sudo apt-get autoremove -y
    elif command -v pacman &>/dev/null; then
        sudo pacman -Sc
    elif command -v brew &>/dev/null; then
        brew cleanup
    fi
}

# List files -- prefer eza > exa > ls
if command -v eza &>/dev/null; then
    alias ls="eza --group-directories-first"
    alias la="eza --group-directories-first -a"
    alias l="eza -a -F --long --header --links --group --group-directories-first --git"
elif command -v exa &>/dev/null; then
    alias ls="exa --group-directories-first"
    alias la="exa --group-directories-first -a"
    alias l="exa -a -F --long --header --links --group --group-directories-first --git"
else
    alias ls="ls --color=auto"
    alias la="ls -a --color=auto"
    alias l="ls"
fi

# Print each PATH entry on a separate line
alias path='echo -e ${PATH//:/\\n}'

# Userlist
alias userlist="cut -d: -f1 /etc/passwd"

# Switch between bash and zsh
# shellcheck disable=SC2139
alias tobash="sudo chsh $USER -s /bin/bash && echo 'Now log out.'"
# shellcheck disable=SC2139
alias tozsh="sudo chsh $USER -s /bin/zsh && echo 'Now log out.'"

# Sleep management
alias disableSleep="sudo systemctl mask sleep.target suspend.target hibernate.target hybrid-sleep.target"
alias enableSleep="sudo systemctl unmask sleep.target suspend.target hibernate.target hybrid-sleep.target"

# Get error messages from journalctl
alias jctl="journalctl -p 3 -xb"

# Lock screen (Linux only - picks random animation if available)
if [ "$(uname -s)" = 'Linux' ]; then
    LockScreens=()
    command -v pipes.sh &>/dev/null && LockScreens+=("pipes.sh")
    command -v cmatrix &>/dev/null && LockScreens+=("cmatrix")
    if [ ${#LockScreens[@]} -gt 0 ]; then
        lock() { ${LockScreens[$((RANDOM % ${#LockScreens[@]}))]}; }
        export -f lock
    fi
    
    # Mirror update (distro-specific)
    if command -v reflector &>/dev/null; then
        # Arch Linux
        alias mirror="sudo reflector -f 30 -l 30 --number 10 --verbose --save /etc/pacman.d/mirrorlist"
    elif command -v pacman-mirrors &>/dev/null; then
        # Manjaro
        alias mirror="sudo pacman-mirrors -f && sudo pacman -Syyu"
    elif command -v apt-get &>/dev/null; then
        # Ubuntu/Debian - no mirror alias needed, apt handles it
        alias mirror="sudo apt-get update"
    fi
fi

###############################################################
# => Tool integrations
###############################################################

# fzf defaults and keybindings (Ctrl+R for history, Ctrl+T for files)
if command -v fzf &>/dev/null; then
    export FZF_DEFAULT_OPTS='--preview "bat --style=numbers --color=always --line-range :500 {}" --height 60% --border -m'
    if command -v ag &>/dev/null; then
        export FZF_DEFAULT_COMMAND='ag --hidden --ignore .git -g ""'
    fi
    eval "$(fzf --bash 2>/dev/null)" || {
        [ -f /usr/share/doc/fzf/examples/key-bindings.bash ] && source /usr/share/doc/fzf/examples/key-bindings.bash
        [ -f /usr/share/doc/fzf/examples/completion.bash ] && source /usr/share/doc/fzf/examples/completion.bash
    }
fi
