#!/usr/bin/env bash

# What the release workflows do, apart from building:
#
#   tools/release.sh plan EVENT REF BEFORE
#       Says what a run releases, as lines for GITHUB_OUTPUT: the tag, and
#       whether to build and to publish. BEFORE is the commit a push moved
#       the branch from.
#   tools/release.sh package DIST TARGET TAG OUT
#       Packs a build into OUT/brazy-TAG-TARGET.tar.gz.
#   tools/release.sh publish TAG COMMIT DIR
#       Releases the archives in DIR, and asks for the Mac build.
#   tools/release.sh attach TAG ARCHIVE
#       Adds the Mac build to a release that is out.
#
# tools/test-release.sh tests it.

set -euo pipefail

# The line of a release's notes that the Mac build replaces.
WAITING="- Mac (Apple silicon): the build is not here yet. It is added to this release once GitHub has a Mac free to make it."

stop() {
    echo "::error::$1" >&2
    exit 1
}

version() { sed -n 's/^version: *//p' | head -n 1 | tr -d '\r'; }

# A release that was left half made is a draft, and is not out.
released() {
    [ "$(gh release view "$1" --repo "$GITHUB_REPOSITORY" --json isDraft --jq .isDraft 2> /dev/null)" = false ]
}

# What CHANGES.md says of a version, without its heading.
changes() {
    [ -f CHANGES.md ] || return 0
    awk -v heading="## $1" '/^## / { inside = $0 == heading; next } inside' CHANGES.md
}

plan() {
    local event="$1" ref="$2" before="$3" new old tag build=true publish=false
    new=$(version < hazy.cabal)
    [ -n "$new" ] || stop "hazy.cabal names no version."
    tag="v$new"
    case "$event" in
        push)
            old=$(git show "$before:hazy.cabal" | version) || stop "The commit before this push, $before, cannot be read."
            if [ "$old" = "$new" ] || [ "$(printf '%s\n' "$old" "$new" | sort -V | tail -n 1)" != "$new" ]; then
                echo "The version was $old and is $new, which is not raised: nothing to release." >&2
                build=false
            elif released "$tag"; then
                echo "$tag is out already: nothing to release." >&2
                build=false
            else
                publish=true
            fi
            ;;
        workflow_dispatch)
            if [ "$ref" = refs/heads/master ]; then
                ! released "$tag" || stop "$tag is out already: raise the version in hazy.cabal first."
                publish=true
            fi
            ;;
    esac
    echo "tag=$tag"
    echo "build=$build"
    echo "publish=$publish"
}

package() {
    local dist="$1" target="$2" tag="$3" out="$4" root name
    root=$(cd "$(dirname "$0")/.." && pwd)
    name="brazy-$tag-$target"
    rm -rf "$out/$name"
    mkdir -p "$out/$name"
    cp -R "$dist/bin" "$dist/lib" "$out/$name"
    cp "$root/LICENSE" "$root/LICENSE-BSL" "$root/README.md" "$out/$name"
    # The LLVM each package's object was made from stays beside it.
    find "$out/$name" -name '*.ll' -delete
    (cd "$out" && tar -czf "$name.tar.gz" "$name")
    rm -rf "${out:?}/$name"
    echo "Packed $out/$name.tar.gz"
}

publish() {
    local tag="$1" commit="$2" dir="$3" notes
    if released "$tag"; then
        echo "$tag is out already."
    else
        (cd "$dir" && sha256sum *.tar.gz > SHA256SUMS && cat SHA256SUMS)
        notes=$(mktemp)
        cat > "$notes" << END
Unpack the archive for your system and put its \`bin\` on your path. Compiling a program to native code also wants \`clang\`.

- Linux (x86-64): \`brazy-$tag-linux-x86_64.tar.gz\`, for Ubuntu 24.04 or anything as new
- Windows (x86-64): \`brazy-$tag-windows-x86_64.tar.gz\`
$WAITING

$(changes "${tag#v}")
END
        gh release create "$tag" "$dir"/*.tar.gz "$dir/SHA256SUMS" --repo "$GITHUB_REPOSITORY" \
            --target "$commit" --title "Brazy $tag" --notes-file "$notes" --generate-notes
    fi
    gh workflow run mac.yml --repo "$GITHUB_REPOSITORY" -f "tag=$tag"
}

attach() {
    local tag="$1" archive="$2" name work
    name=$(basename "$archive")
    work=$(mktemp -d)
    gh release view "$tag" --repo "$GITHUB_REPOSITORY" --json body --jq .body > "$work/before" || stop "There is no release $tag to add to."
    # Replacing the checksums below takes the old ones away first, so an
    # attempt that stopped there left none. They are then made again.
    gh release download "$tag" --repo "$GITHUB_REPOSITORY" --pattern SHA256SUMS --dir "$work" || {
        mkdir "$work/archives"
        gh release download "$tag" --repo "$GITHUB_REPOSITORY" --pattern '*.tar.gz' --dir "$work/archives"
        (cd "$work/archives" && sha256sum *.tar.gz) > "$work/SHA256SUMS"
    }
    { grep -vF "$name" "$work/SHA256SUMS" || true; (cd "$(dirname "$archive")" && sha256sum "$name"); } > "$work/new"
    mv "$work/new" "$work/SHA256SUMS"
    # The archive goes first, so that what the checksums list is there.
    gh release upload "$tag" "$archive" --repo "$GITHUB_REPOSITORY" --clobber
    gh release upload "$tag" "$work/SHA256SUMS" --repo "$GITHUB_REPOSITORY" --clobber
    # GitHub may give the notes back with the line ends of Windows.
    tr -d '\r' < "$work/before" | while IFS= read -r line; do
        if [ "$line" = "$WAITING" ]; then
            line="- Mac (Apple silicon): \`$name\`, for macOS 15 or later. Before the first run, \`xattr -dr com.apple.quarantine\` on the unpacked folder lets macOS open it."
        fi
        printf '%s\n' "$line"
    done > "$work/after"
    gh release edit "$tag" --repo "$GITHUB_REPOSITORY" --notes-file "$work/after"
    echo "Added $name to $tag"
}

command="${1:-}"
case "$command" in
    plan | package | publish | attach) shift; "$command" "$@" ;;
    *) stop "Usage: tools/release.sh plan|package|publish|attach ..." ;;
esac
