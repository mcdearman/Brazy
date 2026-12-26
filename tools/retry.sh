#!/usr/bin/env bash

# tools/retry.sh
#
# Starts again the jobs that GitHub gave up on because no machine was free,
# which happens to the Mac ones: a job that no Mac takes within a quarter of
# an hour is cancelled. Only those are started again, each by itself. A job
# that ran and failed stays failed, and so does one that was cancelled for
# any other reason.
#
# tools/test-release.sh tests it.

set -euo pipefail

API="repos/$GITHUB_REPOSITORY"

# How often GitHub runs one run again before it refuses.
LIMIT=50

FAILED=0

# The first job of a run that no machine took, if there is one. GitHub says
# why a job was cancelled only in what it notes beside it. Starting one again
# starts the run again, so any other one waits for the next time.
untaken() {
    local jobs notes job
    jobs=$(gh api "$API/actions/runs/$1/jobs?per_page=100") || return 1
    for job in $(jq -r '.jobs[] | select(.conclusion == "cancelled" and (.runner_id // 0) == 0) | .id' <<< "$jobs"); do
        notes=$(gh api "$API/check-runs/$job/annotations") || return 1
        if jq -e 'any(.[]; .message | contains("not acquired by Runner"))' <<< "$notes" > /dev/null; then
            echo "$job"
            return 0
        fi
    done
}

# The newest commits there are: of each open pull request, and of master.
PULLS=$(gh api "$API/pulls?state=open&per_page=100" | jq -r '.[].head.sha')
MASTER=$(gh api "$API/git/ref/heads/master" | jq -r .object.sha)

# Whether a run is still of the newest commit of master or its pull request.
# A release's Mac build is of its tag, which does not move.
current() {
    case "$1" in
        workflow_dispatch) true ;;
        pull_request) grep -qxF "$2" <<< "$PULLS" ;;
        *) [ "$2" = "$MASTER" ] ;;
    esac
}

# The Mac builds of releases go first, since the machines take jobs in turn.
for workflow in mac.yml ci.yml; do
    # The newest run for each branch, pull request or release, if it is over
    # and did not pass. An older one has been replaced.
    runs=$(gh api "$API/actions/workflows/$workflow/runs?per_page=100" | jq -c '
        reduce .workflow_runs[] as $run ({seen: {}, kept: []};
            (if $run.event == "workflow_dispatch" then $run.display_title
             else "\($run.event) \($run.head_repository.full_name) \($run.head_branch)" end) as $key
            | if .seen[$key] then . else .seen[$key] = true | .kept += [$run] end)
        | .kept[]
        | select(.status == "completed" and (.conclusion == "failure" or .conclusion == "cancelled"))')
    while read -r run <&3; do
        [ -n "$run" ] || continue
        field() { jq -r ".$1" <<< "$run"; }
        id=$(field id)
        title=$(field display_title)
        event=$(field event)
        current "$event" "$(field head_sha)" || continue
        job=$(untaken "$id") || {
            echo "::error::GitHub did not say what became of run $id ($title)."
            FAILED=1
            continue
        }
        [ -n "$job" ] || continue
        if [ "$(field run_attempt)" -lt "$LIMIT" ]; then
            echo "$title: no machine was free, so job $job is started again."
            gh api -X POST "$API/actions/jobs/$job/rerun" > /dev/null || {
                echo "::error::Job $job of run $id could not be started again."
                FAILED=1
            }
        elif [ "$event" = workflow_dispatch ]; then
            echo "$title: GitHub will not run this one again, so a new one is started."
            gh workflow run "$workflow" --repo "$GITHUB_REPOSITORY" -f "tag=${title##* }" || FAILED=1
        else
            echo "::warning::$title: no machine was free in $LIMIT attempts, and GitHub allows no more. A new commit starts afresh."
        fi
    done 3<<< "$runs"
done

exit "$FAILED"
