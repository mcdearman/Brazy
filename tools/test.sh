#!/usr/bin/env bash

# tools/test.sh [executable]

set -euo pipefail

# Clear out the old test temporaries
rm -rf .test
mkdir .test

# Get the executable or compile it ourselves
if [ "$#" -lt 1 ]; then
    tools/build.sh .test/dist
    HAZY=".test/dist/bin/hazy"
else
    HAZY="$1"
fi

# List the Haskell files under a directory, in a stable order
sources() {
    find "$1" -name '*.hs' | sort
}

# Run the bad parse tests
echo "=== Bad Parse ==="
for bad in $(sources test/bad/parse); do
    echo "Parsing $(basename $bad)"
    $HAZY --debug-fail "Expected" --parse "$bad"
done

# What a parse error says was expected names each token once, however many
# of the alternatives tried there start with it.
echo "Checking that a parse error names each token it expected once"
mkdir -p .test/parse
$HAZY --parse test/bad/parse/ArrowWithoutResult.hs > .test/parse/expected 2>&1 || true
said=$(sed -n 's/^.*expected one of \(.*\) but found.*$/\1/p' .test/parse/expected | tr -d '\033' | sed 's/\[[0-9;]*m//g')
[ -n "$said" ]
if [ "$(echo "$said" | tr ',' '\n' | sed 's/^ *//' | sort | uniq -d)" != "" ]; then
    echo "A token was named twice: $said"
    exit 1
fi

# Run the bad resolve tests
echo "=== Bad Resolve ==="
for bad in $(sources test/bad/resolve); do
    base="${bad%.hs}"
    fail=$(cat "$base.test")
    $HAZY --debug-fail "$fail" --resolve "$bad"
done

# Run the bad resolve tests that take more than one module
for bad_dir in test/bad/modules/*/; do
    fail=$(cat "$bad_dir/test")
    $HAZY --debug-fail "$fail" --resolve "$bad_dir/source"
done

# Run the bad check tests
echo "=== Bad Check ==="
for bad in $(sources test/bad/check); do
    base="${bad%.hs}"
    fail=$(cat "$base.test")
    $HAZY --debug-fail "$fail" --check "$bad"
done

# Run the bad tests whose error is found where Core is made, after checking
echo "=== Bad Core ==="
for bad in $(sources test/bad/core); do
    base="${bad%.hs}"
    fail=$(cat "$base.test")
    $HAZY -q --debug-fail "$fail" "$bad" --run-axcut
done

# Run the bad tests of packages that are compiled to native code. Each of
# their modules is compiled by itself, and what is said is wrong is what is
# wrong with the first of them. What was compiled there before is not left as
# if it were what the package is now.
echo "=== Bad Native ==="
for bad_dir in test/bad/native/*/; do
    fail=$(cat "$bad_dir/test")
    out=".test/bad/$(basename "$bad_dir")"
    mkdir -p "$out"
    touch "$out/objects"
    $HAZY -q --debug-fail "$fail" "$bad_dir/source" --native-object "$out"
    if [ -e "$out/objects" ]; then
        echo "The objects of a package that is wrong are still listed"
        exit 1
    fi
done

# Run the good tests
echo "=== Good ==="
for good in $(sources test/good); do
    $HAZY "$good"
done

# A type that the checker shows can be written back in a signature. Each
# program here ends with "shown :: ()" and "shown = e", so that the checker
# shows the type of e in its error. That type is then written as the
# signature of a name defined as e, and the checker must take it and show
# the same type for that name. The regions it works out are what this
# tests: they are shown as a program writes them.
echo "=== Round Trip ==="
mkdir -p .test/roundtrip
shown() {
    $HAZY --check "$1" 2>&1 | sed -n 's/^.*couldn.t match `( )` with `\(.*\)`$/\1/p'
}
for roundtrip in $(sources test/roundtrip); do
    echo "Writing back $(basename $roundtrip)"
    expression=$(sed -n 's/^shown = //p' "$roundtrip")
    type=$(shown "$roundtrip") || true
    [ -n "$type" ]
    pasted=".test/roundtrip/$(basename $roundtrip)"
    {
        sed '/^shown/d' "$roundtrip"
        printf 'pasted :: %s\npasted = %s\n\nshown :: ()\nshown = pasted\n' "$type" "$expression"
    } > "$pasted"
    again=$(shown "$pasted") || true
    if [ "$type" != "$again" ]; then
        echo "The type shown was $type, and written back it is $again"
        exit 1
    fi
done

# Run the execution tests on the AxCut machine. It is what says a program
# is compiled rightly: it runs AxCut as AxCut is written, with nothing made
# of it. The programs were run as Javascript for that, before there was
# anything else to run them as.
echo "=== Execution (AxCut) ==="
for run_dir in test/run/*/; do
    run=$(basename "$run_dir")
    mkdir -p ".test/$run"
    echo "Running $run"
    $HAZY -q "test/run/$run" --run-axcut > ".test/$run/axcut"
    diff "test/run/$run/result" ".test/$run/axcut"
done

# Linear types change nothing in the code that is made: the LLVM of the
# linear test programs is the same, byte for byte, with every multiplicity
# taken out of them and the pragma's line left blank.
echo "Checking that multiplicities change no code"
for run in linear-types linear-multiplicity; do
    mkdir -p ".test/plain/$run"
    for source in test/run/$run/*.hs; do
        sed -e 's/ %1 -> / -> /g' -e 's/ %Many -> / -> /g' -e 's/ ⊸ / -> /g' \
            -e 's/ %[a-z] -> / -> /g' -e 's/ %(Mult[A-Za-z]* [a-z] [a-z]) -> / -> /g' \
            -e 's/^{-# LANGUAGE LinearTypes #-}$//' -e 's/^import GHC.Types.*$//' \
            "$source" > ".test/plain/$run/$(basename "$source")"
    done
    if grep -q '%\|⊸' .test/plain/$run/*.hs; then
        echo "A multiplicity was left in $run"
        exit 1
    fi
    $HAZY -q "test/run/$run" --debug-llvm > ".test/plain/$run.linear.ll"
    $HAZY -q ".test/plain/$run" --debug-llvm > ".test/plain/$run.plain.ll"
    cmp ".test/plain/$run.linear.ll" ".test/plain/$run.plain.ll"
done

# A place of a region with memory of its own may not be used after the
# region has ended. The checker sees to that, and only an unsafe function
# can do it; the AxCut machine stops a program that does.
echo "Checking that a place of a region that has ended is not used"
if $HAZY -q test/region-ended --run-axcut 2> .test/region-ended; then
    echo "A place of a region was used after the region ended"
    exit 1
fi
grep -q "after the region ended" .test/region-ended

# Every record of more than one field in the compiler is unordered, so that
# it is matched and made by the names of its fields: its module has the
# pragma at its top, or names it in a pragma of its own. A record of one
# field, or one whose constructor is an operator, may be used by where its
# fields are (see "Use UnorderedRecords throughout the compiler" in
# ROADMAP.md). Comments are not looked at, the doc comment of a
# constructor written after its bar included.
echo "=== Unordered Records ==="
for module in $(find compiler -name '*.hs' | sort); do
    grep -q '^{-# LANGUAGE_HAZY UnorderedRecords #-}' "$module" && continue
    ordered=$(awk '
        {
            line = $0
            sub(/(^|[ \t])--+([ \t].*)?$/, "", line)
            text = text " " line
        }
        END {
            named = ""
            for (rest = text; match(rest, /\{-# UnorderedRecords [^#]*#-\}/); rest = substr(rest, RSTART + RLENGTH)) {
                named = named "," substr(rest, RSTART + 21, RLENGTH - 24)
            }
            gsub(/[ \t]/, "", named)
            named = named ","
            for (rest = text; match(rest, /[=|][ \t]*[A-Z][A-Za-z0-9_'"'"']*[ \t]*\{[^{}]*\}/); rest = after) {
                found = substr(rest, RSTART + 1, RLENGTH - 1)
                after = substr(rest, RSTART + RLENGTH)
                constructor = found
                sub(/^[ \t]*/, "", constructor)
                sub(/[ \t]*\{.*$/, "", constructor)
                fields = found
                sub(/^[^{]*\{/, "", fields)
                count = gsub(/::/, "&", fields)
                if (match(fields, /^[ \t]*[a-z_][A-Za-z0-9_'"'"']*[ \t]*,[^:]*::/)) count = 2
                if (count > 1 && index(named, "," constructor ",") == 0) print constructor
            }
        }' "$module")
    if [ -n "$ordered" ]; then
        echo "$module has records whose fields are ordered: $ordered"
        exit 1
    fi
done

# Check that nothing the packages make can come to hold itself. The test
# programs are checked in the same way as they are compiled to be checked,
# below.
echo "=== Cycles ==="
echo "Checking hazy-internal"
$HAZY -q --bare -I runtime/header runtime/source --check-cycles $(cat runtime/flags) > /dev/null
echo "Checking base"
$HAZY -q --bare-runtime library/base/source --check-cycles $(cat library/base/flags) > /dev/null

# Run the execution tests natively. They are compiled to be checked: first
# for anything that could come to hold itself, and then, at the start of
# every function, every count of references is worked out again and
# compared, so that a reference that is lost or given up twice is found
# where it happens. A block that nothing reaches is found as well, so no
# program here makes values that hold themselves.
echo "=== Execution (native) ==="
# The programs are checked as they run: every count of references is worked
# out again and compared. That is asked of the programs and not of the
# compiler, which may be a program that Hazy made too: it keeps things in
# places that refer to each other, and those are never given up.
for run_dir in test/run/*/; do
    run=$(basename "$run_dir")
    mkdir -p ".test/native"
    echo "Running $run"
    $HAZY -q "test/run/$run" --native ".test/native/$run" --checked
    HAZY_CHECK=1 ".test/native/$run" > ".test/native/$run.result"
    diff "test/run/$run/result" ".test/native/$run.result"
done

# A program that opens files, reads one and writes the other, where it is
# run.
echo "Running file"
mkdir -p ".test/native/file"
$HAZY -q "test/file" --native ".test/native/file/run" --checked
cp test/file/input .test/native/file/input
(cd .test/native/file && HAZY_CHECK=1 ./run)
diff test/file/result .test/native/file/output

# A value that refers to itself and cannot go to the top is warned of
echo "Checking that a value that is no longer shared with itself is warned of"
$HAZY -q "test/run/cycles" --native ".test/native/cycles" --checked 2> ".test/native/cycles.warnings"
grep -q "refers to itself" ".test/native/cycles.warnings"

# A branch that can never be reached is warned of where it is checked, and
# so is a signature that can never be used: each line marked "never", and
# nothing else
echo "Checking that what can never be reached is warned of"
$HAZY -q --check "test/run/gadt-unreachable/Main.hs" 2> ".test/native/gadt-unreachable.warnings"
expected=$(grep -n -- '-- never$' test/run/gadt-unreachable/Main.hs | cut -d: -f1 | tr '\n' ' ')
found=$(grep -o 'Main.hs:[0-9]*' ".test/native/gadt-unreachable.warnings" | cut -d: -f2 | tr '\n' ' ')
if [ "$expected" != "$found" ]; then
    echo "Warned of lines $found where lines $expected can never be reached"
    exit 1
fi

# An inline function is put where it is used, and leaves no definition of
# its own in the LLVM, nor another name for one
echo "Checking that an inline function leaves nothing behind"
$HAZY -q "test/run/inline-functions" --debug-llvm > ".test/native/inline-functions.ll"
grep -q '^define i32 @main' ".test/native/inline-functions.ll"
if grep -Eq '^(define .*)?@"(Main\.(square|sumSquares|twice|shown|spread)|Area\.area)' ".test/native/inline-functions.ll"; then
    echo "An inline function has a definition of its own"
    exit 1
fi

# What a strict binder holds is a value, so nothing forces it: a strict
# parameter of choose, and the strict local factor of scaled
echo "Checking that a strict binder is never forced"
$HAZY -q "test/run/strict-values" --debug-sequent > ".test/native/strict-values.sequent"
awk '/^@Main\.choose/{p=1;print;next} /^@|^entry/{p=0} p' ".test/native/strict-values.sequent" > ".test/native/strict-values.choose"
grep -q '^@Main\.choose' ".test/native/strict-values.choose"
if grep -q 'force' ".test/native/strict-values.choose"; then
    echo "A strict parameter is forced"
    exit 1
fi
if grep -q 'factor[^ ]* | force' ".test/native/strict-values.sequent"; then
    echo "A strict local definition is forced"
    exit 1
fi

# A strict parameter holds a value wherever its lambda is: in a method of an
# instance and in a class's default put in an instance, in a lambda in a let
# or a where, and in a lambda or a \case given to a function or given back
# by one. The methods and the local functions of strict-parameters force
# nothing, and given, cased and returned force only their own parameter,
# which is lazy: the lambdas in them take theirs by value. Nor is a strict
# local of a where, in a method or in a function at the top, forced.
echo "Checking that a strict parameter is never forced, wherever its lambda is"
$HAZY -q "test/run/strict-parameters" --debug-sequent > ".test/native/strict-parameters.sequent"
strict_block() {
    awk -v name="@Main.$1" 'index($0, name) == 1 {p=1; print; next} /^@|^entry/ {p=0} p' \
        ".test/native/strict-parameters.sequent" > ".test/native/strict-parameters.block"
    grep -q '^@Main' ".test/native/strict-parameters.block"
}
for name in "instance Pick Main.Box #0" "instance Pick Main.Box #1" "instance Chosen Hazy.Strict" inLet.local inWhere.local; do
    strict_block "$name"
    if grep -q 'force' ".test/native/strict-parameters.block"; then
        echo "A strict parameter of $name is forced"
        exit 1
    fi
done
for name in given cased returned; do
    strict_block "$name"
    if [ "$(grep -c 'force' ".test/native/strict-parameters.block")" != 1 ] \
        || tail -n +2 ".test/native/strict-parameters.block" | grep -q 'fun([a-z]'; then
        echo "A strict parameter of a lambda in $name is forced, or bound by need"
        exit 1
    fi
done
if grep -Eq '(scaled|factor)[^ ]* \| force' ".test/native/strict-parameters.sequent"; then
    echo "A strict local definition in a where is forced"
    exit 1
fi

# A function of a scheme's parameters is one function that takes them all
# at once, with no entry that takes them one at a time, and a call of one
# that is not known gives them all in one application. What has such a
# scheme is a function of the evidence and the parameters, which is a
# value, so the call does not force it first.
echo "Checking that a scheme's parameters are given all at once"
$HAZY -q "test/run/scheme-parameters-calls" --debug-sequent > ".test/native/scheme-parameters-calls.sequent"
for name in combine other; do
    if ! grep -Eq "^@Main\.$name = fun\([^,;]+, [^,;]+, [^,;]+; [^)]+\)\.$" ".test/native/scheme-parameters-calls.sequent" \
        || grep -q "^@Main\.$name\.direct" ".test/native/scheme-parameters-calls.sequent"; then
        echo "$name is not one function of its three parameters"
        exit 1
    fi
done
awk '/^@Main\.loop/{p=1;print;next} /^@|^entry/{p=0} p' ".test/native/scheme-parameters-calls.sequent" > ".test/native/scheme-parameters-calls.loop"
if ! grep -Eq '<a \| apply\([^,;]+, [^,;]+, 3; ' ".test/native/scheme-parameters-calls.loop" \
    || grep -Eq 'apply\([^,;]+; apply\(' ".test/native/scheme-parameters-calls.loop"; then
    echo "The function loop is given is not given its three parameters in one call"
    exit 1
fi

# Two functions that do the same are written once, whatever they are called.
# Each function that nothing outside can see is put on one line without its
# name, and then no line may come twice. The instances that are derived and
# the lists that are gone through make many such functions.
echo "Checking that no function is written twice"
for run in derive-read fusion lend; do
    $HAZY -q "test/run/$run" --debug-llvm > ".test/native/$run.ll"
    awk '/^define internal/ { sub(/@("[^"]*"|[^(]*)\(/, "@("); text = ""; inside = 1 }
         inside { text = text $0 "|" }
         /^}/ && inside { print text; inside = 0 }' ".test/native/$run.ll" \
        | LC_ALL=C sort | uniq -d > ".test/native/$run.twice"
    if [ -s ".test/native/$run.twice" ]; then
        echo "$(wc -l < ".test/native/$run.twice") functions of $run are written more than once, the first of them:"
        head -n 1 ".test/native/$run.twice" | tr '|' '\n'
        exit 1
    fi
done

# Run one test natively as a whole program, with the packages compiled again
echo "=== Execution (native, whole program) ==="
echo "Running hello"
$HAZY -q "test/run/hello" --native ".test/native/hello-whole" --whole --checked
HAZY_CHECK=1 ".test/native/hello-whole" > ".test/native/hello-whole.result"
diff "test/run/hello/result" ".test/native/hello-whole.result"

# Run one test natively at the optimization levels that are not the default
echo "=== Execution (native, other optimization levels) ==="
for level in 0 2; do
    echo "Running eval-apply at -O$level"
    $HAZY -q "test/run/eval-apply" --native ".test/native/eval-apply-O$level" -O$level --checked
    HAZY_CHECK=1 ".test/native/eval-apply-O$level" > ".test/native/eval-apply-O$level.result"
    diff "test/run/eval-apply/result" ".test/native/eval-apply-O$level.result"
done

# Build each test package, and run the program that uses it
echo "=== Packages ==="
for package_dir in test/package/*/; do
    package=$(basename "$package_dir")
    out=".test/package/$package"
    mkdir -p "$out"
    echo "Running $package"
    $HAZY -q "test/package/$package/library" -o "$out/library" --pack
    $HAZY -q "test/package/$package/library" --native-object "$out/library/native"
    # There is an object for each module, and the package says which they are
    modules=$(sources "test/package/$package/library" | wc -l)
    if [ "$(wc -l < "$out/library/native/objects")" -ne "$modules" ]; then
        echo "The package $package was not compiled a module at a time"
        exit 1
    fi
    $HAZY -q "test/package/$package/source" --package "./$out/library" --run-axcut > "$out/axcut.result"
    diff "test/package/$package/result" "$out/axcut.result"
    $HAZY -q "test/package/$package/source" --package "./$out/library" --native "$out/native" --checked
    HAZY_CHECK=1 "$out/native" > "$out/native.result"
    diff "test/package/$package/result" "$out/native.result"
done

# Run the interactive session tests
echo "=== Interactive ==="
for repl_dir in test/repl/*/; do
    repl=$(basename "$repl_dir")
    mkdir -p ".test/repl/$repl"
    echo "Running $repl"
    $HAZY --repl < "test/repl/$repl/input" > ".test/repl/$repl/result" 2>&1
    diff "test/repl/$repl/result" ".test/repl/$repl/result"
done
