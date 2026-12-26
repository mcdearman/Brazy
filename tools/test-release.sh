#!/usr/bin/env bash

# tools/test-release.sh
#
# Tests tools/release.sh and tools/retry.sh against a stand-in for `gh`,
# which keeps releases in a folder and answers from files. Nothing here
# reaches GitHub.

set -euo pipefail

TOOLS=$(cd "$(dirname "$0")" && pwd)
WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT

mkdir "$WORK/bin"
export PATH="$WORK/bin:$PATH"
export GITHUB_REPOSITORY=owner/brazy

cat > "$WORK/bin/gh" << 'GH'
#!/usr/bin/env bash
# GH_STATE/releases/TAG/{assets/,notes,target}, GH_STATE/api/PATH.json, and
# what was asked for that changes something in GH_STATE/log.
set -euo pipefail
name() { printf '%s' "$1" | tr -c 'A-Za-z0-9' '_'; }
command="$1"; shift
if [ "$command" = api ]; then
    if [ "$1" = -X ]; then
        echo "$2 $3" >> "$GH_STATE/log"
        [ ! -e "$GH_STATE/refuse" ] || { echo "refused" >&2; exit 1; }
        exit 0
    fi
    file="$GH_STATE/api/$(name "$1").json"
    [ -f "$file" ] || { echo "no such thing: $1" >&2; exit 1; }
    cat "$file"
    exit 0
fi
action="$1"; shift
words=() notes="" target="" pattern="" dir="" field="" json=""
while [ "$#" -gt 0 ]; do
    case "$1" in
        --repo | --title) shift ;;
        --notes-file) notes="$2"; shift ;;
        --target) target="$2"; shift ;;
        --pattern) pattern="$2"; shift ;;
        --dir) dir="$2"; shift ;;
        --field | -f) field="$2"; shift ;;
        --json) json="$2"; shift ;;
        --jq) shift ;;
        --clobber | --generate-notes) ;;
        -*) echo "unknown: $1" >&2; exit 2 ;;
        *) words+=("$1") ;;
    esac
    shift
done
release="$GH_STATE/releases/${words[0]}"
case "$command $action" in
    "workflow run") echo "run ${words[0]} $field" >> "$GH_STATE/log" ;;
    "release create")
        [ ! -d "$release" ] || [ -e "$release/draft" ] || exit 1
        rm -rf "$release"
        mkdir -p "$release/assets"
        cp "${words[@]:1}" "$release/assets"
        cp "$notes" "$release/notes"
        echo "$target" > "$release/target"
        ;;
    "release view")
        [ -d "$release" ] || exit 1
        case "$json" in
            isDraft) if [ -e "$release/draft" ]; then echo true; else echo false; fi ;;
            body) cat "$release/notes" ;;
            *) echo "unknown: --json $json" >&2; exit 2 ;;
        esac
        ;;
    "release edit") [ -d "$release" ] || exit 1; cp "$notes" "$release/notes" ;;
    "release upload") [ -d "$release" ] || exit 1; cp "${words[@]:1}" "$release/assets" ;;
    "release download") [ -d "$release" ] || exit 1; cp "$release/assets/"$pattern "$dir" ;;
    *) echo "unknown: $command $action" >&2; exit 2 ;;
esac
GH
chmod +x "$WORK/bin/gh"

FAILED=0
fail() { echo "  FAILED: $1"; FAILED=1; }

# Starts a test, with nothing on GitHub.
start() {
    echo "$1"
    export GH_STATE="$WORK/state"
    rm -rf "$GH_STATE" "$WORK/here"
    mkdir -p "$GH_STATE/api" "$GH_STATE/releases" "$WORK/here"
    : > "$GH_STATE/log"
    cd "$WORK/here"
}

answer() { cat > "$GH_STATE/api/$(printf '%s' "$1" | tr -c 'A-Za-z0-9' '_').json"; }
same() { [ "$2" = "$3" ] || fail "$1: expected '$2', got '$3'"; }
has() { grep -qF -- "$2" "$1" || fail "$(basename "$1") lacks '$2'"; }
lacks() { ! grep -qF -- "$2" "$1" || fail "$(basename "$1") has '$2'"; }

echo "=== What a run releases ==="

# plan EVENT REF BEFORE, in a repository whose master went from version
# 0.1.0.0 to the one given.
repository() {
    git init -q -b master .
    git config user.name test
    git config user.email test@example.com
    printf 'cabal-version: 2.4\nname: hazy\nversion: 0.1.0.0\n' > hazy.cabal
    git add . && git commit -qm one
    printf 'cabal-version: 2.4\nname: hazy\nversion: %s\nsynopsis: x\n' "$1" > hazy.cabal
    git add . && git commit -qm two
}
planned() { "$TOOLS/release.sh" plan "$@" 2> /dev/null | tr '\n' ' ' || true; }

start "A push that raises the version releases it"
repository 0.2.0.0
same plan "tag=v0.2.0.0 build=true publish=true " "$(planned push refs/heads/master "$(git rev-parse HEAD~1)")"

start "A push that leaves the version alone releases nothing"
repository 0.1.0.0
same plan "tag=v0.1.0.0 build=false publish=false " "$(planned push refs/heads/master "$(git rev-parse HEAD~1)")"

start "A push that lowers the version releases nothing"
repository 0.0.9.0
same plan "tag=v0.0.9.0 build=false publish=false " "$(planned push refs/heads/master "$(git rev-parse HEAD~1)")"

start "Versions are compared as numbers"
repository 0.10.0.0
same plan "tag=v0.10.0.0 build=true publish=true " "$(planned push refs/heads/master "$(git rev-parse HEAD~1)")"

start "A push of a version that is out already releases nothing"
repository 0.2.0.0
mkdir -p "$GH_STATE/releases/v0.2.0.0" && touch "$GH_STATE/releases/v0.2.0.0/notes"
same plan "tag=v0.2.0.0 build=false publish=false " "$(planned push refs/heads/master "$(git rev-parse HEAD~1)")"

start "A push whose earlier commit cannot be read stops, and releases nothing"
repository 0.2.0.0
if "$TOOLS/release.sh" plan push refs/heads/master 0000000000000000000000000000000000000000 > out 2>&1; then fail "it went on"; fi
lacks out publish=true

start "Run by hand on master, it releases the version there"
repository 0.1.0.0
same plan "tag=v0.1.0.0 build=true publish=true " "$(planned workflow_dispatch refs/heads/master "")"

start "Run by hand on master for a version that is out, it stops"
repository 0.1.0.0
mkdir -p "$GH_STATE/releases/v0.1.0.0" && touch "$GH_STATE/releases/v0.1.0.0/notes"
if "$TOOLS/release.sh" plan workflow_dispatch refs/heads/master "" > out 2>&1; then fail "it went on"; fi
has out "is out already"

start "Run by hand on a branch, it builds and publishes nothing"
repository 0.2.0.0
same plan "tag=v0.2.0.0 build=true publish=false " "$(planned workflow_dispatch refs/heads/other "")"

start "A pull request builds and publishes nothing"
repository 0.2.0.0
same plan "tag=v0.2.0.0 build=true publish=false " "$(planned pull_request refs/pull/1/merge "")"

echo "=== Packing ==="

start "What is packed has the compiler, its packages and the licences, and no LLVM left over"
mkdir -p dist/bin dist/lib/hazy/packages/base
echo compiler > dist/bin/hazy
touch dist/.built dist/lib/hazy/packages/base/native.o dist/lib/hazy/packages/base/native.ll
"$TOOLS/release.sh" package dist linux-x86_64 v0.2.0.0 out > /dev/null || fail "it stopped"
tar -tzf out/brazy-v0.2.0.0-linux-x86_64.tar.gz > list || fail "there is no archive"
has list brazy-v0.2.0.0-linux-x86_64/bin/hazy
has list brazy-v0.2.0.0-linux-x86_64/lib/hazy/packages/base/native.o
has list brazy-v0.2.0.0-linux-x86_64/LICENSE
has list brazy-v0.2.0.0-linux-x86_64/LICENSE-BSL
lacks list native.ll
lacks list .built

echo "=== Publishing, and the Mac build after it ==="

archives() {
    mkdir -p out
    for target in "$@"; do echo "$target" > "out/brazy-v0.2.0.0-$target.tar.gz"; done
}
R="$WORK/state/releases/v0.2.0.0"

start "A release goes out without the Mac build, says so, and asks for it"
archives linux-x86_64 windows-x86_64
"$TOOLS/release.sh" publish v0.2.0.0 abc123 out > /dev/null
same assets "SHA256SUMS brazy-v0.2.0.0-linux-x86_64.tar.gz brazy-v0.2.0.0-windows-x86_64.tar.gz" "$(ls "$R/assets" | tr '\n' ' ' | sed 's/ $//')"
(cd "$R/assets" && sha256sum --quiet -c SHA256SUMS) || fail "the checksums are wrong"
same target abc123 "$(cat "$R/target")"
has "$R/notes" "is not here yet"
has "$GH_STATE/log" "run mac.yml tag=v0.2.0.0"

start "A release says what CHANGES.md has for its version, and nothing of another"
archives linux-x86_64
printf '# Changes\n\n## 0.3.0.0\n\n- later\n\n## 0.2.0.0\n\n- this one\n\n### Known gaps\n\n- a gap\n\n## 0.1.0.0\n\n- earlier\n' > CHANGES.md
"$TOOLS/release.sh" publish v0.2.0.0 abc123 out > /dev/null
has "$R/notes" "- this one"
has "$R/notes" "### Known gaps"
has "$R/notes" "- a gap"
lacks "$R/notes" "- later"
lacks "$R/notes" "- earlier"

start "Publishing again leaves the release alone and asks for the Mac build again"
archives linux-x86_64
"$TOOLS/release.sh" publish v0.2.0.0 abc123 out > /dev/null
echo changed > "$R/notes"
"$TOOLS/release.sh" publish v0.2.0.0 abc123 out > /dev/null
same notes changed "$(cat "$R/notes")"
same asked 2 "$(grep -c "run mac.yml" "$GH_STATE/log")"

start "A release left half made is made again"
archives linux-x86_64
mkdir -p "$R/assets" && touch "$R/draft" "$R/notes"
"$TOOLS/release.sh" publish v0.2.0.0 abc123 out > /dev/null || fail "it stopped"
[ ! -e "$R/draft" ] || fail "it is a draft still"
[ -f "$R/assets/SHA256SUMS" ] || fail "it has no checksums"

start "The Mac build joins the same release, its checksums and its notes"
archives linux-x86_64 windows-x86_64
"$TOOLS/release.sh" publish v0.2.0.0 abc123 out > /dev/null
echo "What changed: everything" >> "$R/notes"
rm -r out && archives macos-arm64
"$TOOLS/release.sh" attach v0.2.0.0 out/*.tar.gz > /dev/null
same assets 4 "$(ls "$R/assets" | wc -l | tr -d ' ')"
same checksums 3 "$(wc -l < "$R/assets/SHA256SUMS" | tr -d ' ')"
(cd "$R/assets" && sha256sum --quiet -c SHA256SUMS) || fail "the checksums are wrong"
lacks "$R/notes" "is not here yet"
has "$R/notes" "macos-arm64"
has "$R/notes" "What changed: everything"

start "A Mac build added twice is there once, with the checksum of the last"
archives linux-x86_64
"$TOOLS/release.sh" publish v0.2.0.0 abc123 out > /dev/null
rm -r out && archives macos-arm64
"$TOOLS/release.sh" attach v0.2.0.0 out/*.tar.gz > /dev/null
echo again >> out/brazy-v0.2.0.0-macos-arm64.tar.gz
"$TOOLS/release.sh" attach v0.2.0.0 out/*.tar.gz > /dev/null
same checksums 2 "$(wc -l < "$R/assets/SHA256SUMS" | tr -d ' ')"
(cd "$R/assets" && sha256sum --quiet -c SHA256SUMS) || fail "the checksums are wrong"
same notes 1 "$(grep -c "macos-arm64" "$R/notes")"

start "Checksums lost halfway through adding the Mac build are made again"
archives linux-x86_64 windows-x86_64
"$TOOLS/release.sh" publish v0.2.0.0 abc123 out > /dev/null
rm "$R/assets/SHA256SUMS"
rm -r out && archives macos-arm64
"$TOOLS/release.sh" attach v0.2.0.0 out/*.tar.gz > /dev/null 2>&1 || fail "it stopped"
same checksums 3 "$(cat "$R/assets/SHA256SUMS" 2> /dev/null | wc -l | tr -d ' ')"
(cd "$R/assets" && sha256sum --quiet -c SHA256SUMS) || fail "the checksums are wrong"

start "A Mac build for a release that is not there stops"
archives macos-arm64
if "$TOOLS/release.sh" attach v0.2.0.0 out/*.tar.gz > /dev/null 2>&1; then fail "it went on"; fi

echo "=== Jobs no machine was free for ==="

API=repos/owner/brazy
NONE='[{"message": "The job was not acquired by Runner of type hosted even after multiple attempts"}]'
REPLACED='[{"message": "Canceling since a higher priority waiting request for ci-refs/heads/master exists"}]'

# run ID EVENT BRANCH SHA STATUS CONCLUSION ATTEMPT TITLE
run() {
    printf '{"id": %s, "event": "%s", "head_branch": "%s", "head_sha": "%s", "status": "%s", "conclusion": "%s", "run_attempt": %s, "display_title": "%s", "head_repository": {"full_name": "owner/brazy"}}' "$@"
}
runs() { local file="$1"; shift; (IFS=,; echo "{\"workflow_runs\": [$*]}") | answer "$API/actions/workflows/$file/runs?per_page=100"; }
job() { printf '{"id": %s, "name": "%s", "conclusion": "%s", "runner_id": %s}' "$@"; }
jobs() { local id="$1"; shift; (IFS=,; echo "{\"jobs\": [$*]}") | answer "$API/actions/runs/$id/jobs?per_page=100"; }
# Nothing ran, and master is at aaa.
quiet() {
    runs ci.yml
    runs mac.yml
    echo '[]' | answer "$API/pulls?state=open&per_page=100"
    echo '{"object": {"sha": "aaa"}}' | answer "$API/git/ref/heads/master"
}
retried() { "$TOOLS/retry.sh" > out 2>&1 || fail "it stopped: $(cat out)"; tr '\n' ' ' < "$GH_STATE/log" | sed 's/ $//'; }

start "With nothing to start again, it does nothing"
quiet
same started "" "$(retried)"

start "A Mac job on master that no machine took is started again, and it alone"
quiet
runs ci.yml "$(run 1 push master aaa completed failure 1 x)"
jobs 1 "$(job 11 Test cancelled 0)" "$(job 12 "Test (Linux)" failure 7)"
echo "$NONE" | answer "$API/check-runs/11/annotations"
same started "POST $API/actions/jobs/11/rerun" "$(retried)"

start "A Mac job that ran and failed is left failed"
quiet
runs ci.yml "$(run 1 push master aaa completed failure 1 x)"
jobs 1 "$(job 11 Test failure 5)"
same started "" "$(retried)"

start "A job cancelled for a newer push is left alone"
quiet
runs ci.yml "$(run 1 push master aaa completed cancelled 1 x)"
jobs 1 "$(job 11 Test cancelled 0)"
echo "$REPLACED" | answer "$API/check-runs/11/annotations"
same started "" "$(retried)"

start "A commit that is no longer the newest is left alone"
quiet
runs ci.yml "$(run 1 push master old completed failure 1 x)"
jobs 1 "$(job 11 Test cancelled 0)"
echo "$NONE" | answer "$API/check-runs/11/annotations"
same started "" "$(retried)"

start "A run still going is left alone, and so is the one before it"
quiet
runs ci.yml "$(run 2 push master aaa in_progress "" 2 x)" "$(run 1 push master aaa completed failure 1 x)"
jobs 1 "$(job 11 Test cancelled 0)"
echo "$NONE" | answer "$API/check-runs/11/annotations"
same started "" "$(retried)"

start "An open pull request is started again, a closed one is not"
quiet
runs ci.yml "$(run 1 pull_request open bbb completed failure 3 x)" "$(run 2 pull_request closed ccc completed failure 1 x)"
echo '[{"head": {"sha": "bbb"}}]' | answer "$API/pulls?state=open&per_page=100"
for id in 1 2; do
    jobs $id "$(job 1$id Test cancelled 0)"
    echo "$NONE" | answer "$API/check-runs/1$id/annotations"
done
same started "POST $API/actions/jobs/11/rerun" "$(retried)"

start "The Mac build of every release that lacks one is started again"
quiet
runs mac.yml "$(run 3 workflow_dispatch master old completed failure 1 "Mac build of v0.3.0.0")" "$(run 2 workflow_dispatch master older completed success 1 "Mac build of v0.2.0.0")" "$(run 1 workflow_dispatch master oldest completed failure 9 "Mac build of v0.1.0.0")"
for id in 1 3; do
    jobs $id "$(job 1$id "Mac" cancelled 0)"
    echo "$NONE" | answer "$API/check-runs/1$id/annotations"
done
same started "POST $API/actions/jobs/13/rerun POST $API/actions/jobs/11/rerun" "$(retried)"

start "The Mac build of a release is asked for before the tests are"
quiet
runs ci.yml "$(run 1 push master aaa completed failure 1 x)"
runs mac.yml "$(run 2 workflow_dispatch master old completed failure 1 "Mac build of v0.1.0.0")"
for id in 1 2; do
    jobs $id "$(job 1$id "Mac" cancelled 0)"
    echo "$NONE" | answer "$API/check-runs/1$id/annotations"
done
same started "POST $API/actions/jobs/12/rerun POST $API/actions/jobs/11/rerun" "$(retried)"

start "A Mac build GitHub will not run again is asked for afresh"
quiet
runs mac.yml "$(run 1 workflow_dispatch master old completed failure 50 "Mac build of v0.1.0.0")"
jobs 1 "$(job 11 "Mac" cancelled 0)"
echo "$NONE" | answer "$API/check-runs/11/annotations"
same started "run mac.yml tag=v0.1.0.0" "$(retried)"

start "A test run GitHub will not run again is left, and is no failure"
quiet
runs ci.yml "$(run 1 push master aaa completed failure 50 x)"
jobs 1 "$(job 11 Test cancelled 0)"
echo "$NONE" | answer "$API/check-runs/11/annotations"
same started "" "$(retried)"

start "Of two jobs of one run, one is started again at a time"
quiet
runs ci.yml "$(run 1 push master aaa completed failure 1 x)"
jobs 1 "$(job 11 Test cancelled 0)" "$(job 12 "Test (Linux)" cancelled 0)"
for id in 11 12; do echo "$NONE" | answer "$API/check-runs/$id/annotations"; done
same started "POST $API/actions/jobs/11/rerun" "$(retried)"

start "When GitHub does not answer, it goes on to the others and then fails"
quiet
runs mac.yml "$(run 3 workflow_dispatch master old completed failure 1 "Mac build of v0.3.0.0")" "$(run 1 workflow_dispatch master oldest completed failure 9 "Mac build of v0.1.0.0")"
jobs 1 "$(job 11 "Mac" cancelled 0)"
echo "$NONE" | answer "$API/check-runs/11/annotations"
if "$TOOLS/retry.sh" > out 2>&1; then fail "it passed"; fi
same started "POST $API/actions/jobs/11/rerun" "$(cat "$GH_STATE/log")"

start "When GitHub refuses, it goes on to the others and then fails"
quiet
touch "$GH_STATE/refuse"
runs mac.yml "$(run 3 workflow_dispatch master old completed failure 1 "Mac build of v0.3.0.0")" "$(run 1 workflow_dispatch master oldest completed failure 9 "Mac build of v0.1.0.0")"
for id in 1 3; do
    jobs $id "$(job 1$id "Mac" cancelled 0)"
    echo "$NONE" | answer "$API/check-runs/1$id/annotations"
done
if "$TOOLS/retry.sh" > out 2>&1; then fail "it passed"; fi
same asked 2 "$(wc -l < "$GH_STATE/log" | tr -d ' ')"

if [ "$FAILED" -ne 0 ]; then
    echo "Some tests failed"
    exit 1
fi
echo "All passed"
