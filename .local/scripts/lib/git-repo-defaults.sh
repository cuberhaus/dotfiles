#!/usr/bin/env bash
# Shared post-clone/pull git configuration for clone-all, clone-team, etc.

resolve_repo_subdir() {
    local topics="${1:-}"
    case ",$topics," in
        *,hackathon,*|*,datathon,*)                         printf 'hackathons\n' ;;
        *,upc,*|*,coursework,*)                             printf 'coursework\n' ;;
        *,job-search,*|*,interview-prep,*|*,cv,*|*,resume,*) printf 'personal\n' ;;
        *)                                                  printf '\n' ;;
    esac
}

resolve_repo_dir() {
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
repo_prune_blocker() {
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
configure_tracked_repo_git() {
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
