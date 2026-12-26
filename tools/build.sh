#!/bin/bash

# tools/build.sh [folder]

set -euo pipefail

# Set the default directory to .dist 
if [ "$#" -lt 1 ]; then
    DIST=.dist
else
    DIST="$1"
fi

# Setup the distribution
PACKAGE=$DIST/lib/hazy/packages

mkdir -p $DIST/bin
rm -rf $PACKAGE
mkdir -p $PACKAGE

# Compile the compiler
cabal build hazy

# Get the compiler from Cabal's store. Where it is is the last line Cabal
# prints: it may say other things first, when it fetches what it builds from.
HAZY=$(cabal list-bin hazy | tail -n 1)

# Copy the compiler while preserving the file extension
# It is copied beside its place and then moved there, so that the old file is
# replaced and never written over: macOS kills, and can hang, a program whose
# file was overwritten in place.
cp $HAZY $DIST/bin/$(basename $HAZY).new
mv -f $DIST/bin/$(basename $HAZY).new $DIST/bin/$(basename $HAZY)

# Compile the native runtime
(cd runtime/native && cargo build --release --quiet)
mkdir -p $DIST/lib/hazy/native
# The library has one name where the linker is Microsoft's and another
# everywhere else.
if [ -f runtime/native/target/release/hazy_runtime.lib ]; then
    cp runtime/native/target/release/hazy_runtime.lib $DIST/lib/hazy/native/hazy_runtime.lib
else
    cp runtime/native/target/release/libhazy_runtime.a $DIST/lib/hazy/native/libhazy_runtime.a
fi

# Copy and Compile the runtime. Every module the runtime package lists is
# copied beside its header, so that base can import it.
mkdir -p $PACKAGE/hazy-internal/header

cp runtime/package $PACKAGE/hazy-internal/package

for FILE in $(tail -n +2 runtime/package); do
    if [ -f runtime/header/$FILE ]; then
        FROM=runtime/header/$FILE
    else
        FROM=runtime/source/$FILE
    fi
    mkdir -p $(dirname $PACKAGE/hazy-internal/header/$FILE)
    cp $FROM $PACKAGE/hazy-internal/header/$FILE
done

# Pack base: its source, and what says which modules it has
$DIST/bin/hazy --pack --bare-runtime library/base/source -o $PACKAGE/base $(cat library/base/flags)

# Compile both packages to native objects, one for each module, for programs to
# link against. The two are compiled at once: each has a module that takes far
# longer than the rest, and what is left of one fills the time of the other's.
$DIST/bin/hazy --bare -I runtime/header runtime/source\
 -O2 --native-object $PACKAGE/hazy-internal/native $(cat runtime/flags) &
INTERNAL=$!
$DIST/bin/hazy --bare-runtime library/base/source\
 -O2 --native-object $PACKAGE/base/native $(cat library/base/flags) &
BASE=$!
trap 'kill $INTERNAL $BASE 2> /dev/null; exit 130' INT TERM
FAILED=
wait $INTERNAL || FAILED=1
wait $BASE || FAILED=1
[ -z "$FAILED" ]
