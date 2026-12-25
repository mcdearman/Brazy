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

# The jobs of a run that no machine took. GitHub says why a job was
# cancelled only in what it notes beside it.
untaken() {
    local job
    for job in $(gh api "$API/actions/runs/$1/jobs?per_page=100" |
        jq -r '.jobs[] | select(.conclusion == "cancelled" and (.runner_id // 0) == 0) | .id'); do
        if gh api "$API/check-runs/$job/annotations" |
            jq -e 'any(.[]; .message | contains("not acquired by Runner"))' > /dev/null; then
            echo "$job"
        fi
    done
}

# Whether a run is still of the newest commit of its branch or pull request.
# A release's Mac build is of its tag, which does not move.
current() {
    local event="$1" branch="$2" sha="$3"
    case "$event" in
        workflow_dispatch) true ;;
        pull_request) gh api "$API/pulls?state=open&per_page=100" | jq -e --arg sha "$sha" 'any(.[]; .head.sha == $sha)' > /dev/null ;;
        *) [ "$(gh api "$API/git/ref/heads/$branch" | jq -r .object.sha)" = "$sha" ] ;;
    esac
}

for workflow in ci.yml mac.yml; do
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
        current "$(field event)" "$(field head_branch)" "$(field head_sha)" || continue
        jobs=$(untaken "$id")
        [ -n "$jobs" ] || continue
        if [ "$(field run_attempt)" -ge "$LIMIT" ] && [ "$(field event)" = workflow_dispatch ]; then
            echo "$title: GitHub will not run this one again, so a new one is started."
            gh workflow run "$workflow" --repo "$GITHUB_REPOSITORY" -f "tag=${title##* }"
            continue
        fi
        for job in $jobs; do
            echo "$title: no machine was free for job $job, so it is started again."
            gh api -X POST "$API/actions/jobs/$job/rerun" > /dev/null || {
                echo "::error::Job $job of run $id could not be started again."
                FAILED=1
            }
        done
    done 3<<< "$runs"
done

exit "$FAILED"
