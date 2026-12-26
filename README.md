# Brazy

> **This is a fork, and a research project.** Brazy is Chris McDearman's fork
> of [Hazy](https://github.com/Superstar64/Hazy), the Haskell compiler by
> Freddy (Superstar64). It takes Freddy's ideas for Haskell and builds one
> opinionated version of each, all the way to native code, so that there is
> something running to look at, argue with and take from. Nothing here waits
> for a design from Freddy: where his notes leave a question open, Brazy picks
> an answer and writes down what else it could have been. None of it is what
> Hazy will do, and the work here is not necessarily his. The fork has
> Freddy's blessing. It keeps Hazy's git history and Hazy's licenses. What it
> has built and what is left is in [ROADMAP.md](ROADMAP.md). The rest of this
> file is Hazy's README, with additions for what the fork has added; where it
> says "I", that is Hazy's author.
>
> **AI use.** Most of the work that is in this fork and not in Hazy was written
> by an AI coding assistant (Anthropic's Claude, through Claude Code) under
> Chris's direction. This includes the sequent calculus and AxCut
> intermediate languages, the LLVM backend, the Rust runtime, the REPL and the
> roadmap. Those commits carry a `Co-Authored-By: Claude` line. Freddy's
> blessing is for the fork as a whole: he has not reviewed this code, and it
> should not be taken as his work or as approved by him. It is tested by
> running programs on a reference machine for AxCut and as native code, but
> it is experimental, so read it with care before relying on it.

# The Hazy Haskell Compiler

Hazy is a Haskell compiler where I plan to experiment on making Haskell more
performant.

As of now the project is in a very early stages. The compiler currently unable
to bootstrap itself, the standard library isn't implemented yet, some major
Haskell features are missing, only a test Javascript backend is implemented.

# TODOs

- Use `UnorderedRecords` all throughout compiler
- Add top level documentation to all modules

# Missing

- Deriving (Partial)
- GADTs (Partial)
- Polymorphic Components
- Strict Functions
- Some Builtin Instances

# Milestones Checklist

- [ ] Standard Library
- [ ] Bootstrapping

# Quickstart

Ensure that GHC 9.14 and Cabal 3.16 are downloaded. Other GHC and Cabal versions
will probably work too but aren't tested regularly. Programs are compiled to
native code, which wants `clang` and `cargo`.

```sh
# (optional) Tell Cabal to use GHC 9.14
cabal configure --with-compiler=ghc-9.14

# Run the build script
tools/build.sh .dist

# Add the compiler to the path for testing
export PATH=.dist/bin:$PATH

# Compile hello world to a native executable (this wants clang and cargo)
hazy test/run/hello/source --native .hello/hello

# Run hello world
.hello/hello
```

# Releases

Raising the version in `hazy.cabal` releases it once that is on master.
Running the Release workflow by hand on master releases the version already
there. The compiler is built, tested and packed for Linux and Windows, and the
release goes out with those two.

The Mac build does not hold a release up, because GitHub often has no arm64
Mac free. A workflow of its own makes it from the release's tag and adds it to
the same release. A Mac job that no machine took, there or in the tests of
master and of pull requests, is started again every hour until one does. A
Mac job that ran and failed is not: it stays failed.

# Windows

Everything here works on Windows 10 or later: the compiler, the interactive
session and native code. The build and the tests are shell scripts, so they
are run from Git Bash, with `make`, GHC, Cabal, Bun, `cargo` and `clang` on
the path. `clang` is the one that comes with LLVM for Windows and uses
Microsoft's linker, so Visual Studio's build tools have to be installed too.

A native program is `PATH.exe`. A call passes four arguments in registers
there and the rest through memory, where the other systems pass eight,
because LLVM cannot guarantee a tail call that passes arguments on the stack
on Windows.

# Native Code

`hazy SOURCE --native PATH` compiles a program to a native executable. It
writes LLVM IR to `PATH.ll` and has `clang` compile it and link it with the
runtime in `runtime/native`, which is written in Rust. Both `clang` and
`cargo` are needed. The tests are run for every change on arm64 macOS, on
x86-64 Linux and on x86-64 Windows.

```sh
make run ARGS="test/run/hello/source --native .hello"
./.hello
```

Only the program's own modules are compiled. The packages it loads were
compiled when they were made, and are linked in. `--whole` compiles everything
together instead.

Memory is freed by counting references, and by nothing else: there is no
garbage collector. Counting cannot free a value that holds itself, so the
compiler makes none. A value in a `let` or a `where` that refers to itself
goes to the top of the program if it uses nothing of where it is. If it does,
it refers to a copy of itself, worked out again where it is first wanted, and
the compiler warns of it: the value is no longer shared with itself, which can
cost a great deal of time. Inside the functions it holds, as in the methods of
a local instance, the copy is made once with the value and shared by every
call. Defining it at the top of the module keeps it shared.

Two environment variables are read by a compiled program:

* `HAZY_STATS`: at exit, print how many blocks were allocated, how many were
  built in the place of another, how many calls lent what they passed, and
  how many blocks were freed.
* `HAZY_CHECK`: at exit, work every count of references out again, and stop
  if one is wrong or if a block is left that nothing reaches. A program
  compiled with `--checked` does this at the start of every function as well,
  or, given a number, after every so many allocations. That costs a test at
  the start of every function, so it is for testing the compiler.

A value is built in the place of one that was just taken apart, when that was
the last reference to it. `--no-reuse` turns this off, and `tools/bench.sh`
compiles the programs in `bench` both ways and prints what each allocated.

# Interactive Session

`hazy --repl` starts a prompt. An expression is evaluated: an `IO` action is
run and any other value is shown. Declarations are added to the session, and
declaring a name again replaces the entry that declared it.

```
> double :: Int -> Int
  double x = x + x

> double 21
42
```

Enter submits an entry once it parses. An entry that does not parse yet is
carried on to the next line, and a blank line ends it. Alt-Enter or Ctrl-J
starts a new line whatever the entry looks like. `:help` lists the commands,
which include `:load PATH`, `:sequent EXPR` and `:axcut EXPR`.

`:ir EXPR` opens a full-screen viewer on an expression, or on a definition if
it is given the name of one, with a page for each form the compiler puts it
in: Core, the sequent calculus, AxCut and LLVM IR. Tab moves to the next
page, Shift-Tab to the one before, the arrow keys and Page Up and Page Down
scroll, and `q` closes it. The viewer is the small library in `viewer`, which
wraps the `brick` package.

Entries are compiled as a whole module each time and run on the AxCut machine,
so the session is subject to everything the compiler is.

The line editor is [lambline](https://github.com/mcdearman/lambline), which
`cabal.project` fetches at a pinned commit.

# Errors

Errors are shown against the source they are in. The drawing is done by the
small library in `diagnostics`, which wraps the `diagnose` package and knows
nothing about the compiler. `Error.report` turns a `HazyError` into one of its
reports.

# Running From Source

The `Makefile` in the project root builds the compiler and its packages when
their sources have changed, and runs them:

```sh
make                 # build
make run             # start an interactive session
make run ARGS="test/run/hello/source --run-axcut"
make test            # run the tests
```

# Packages

Hazy has a bare minimum package system at the moment. A package is a directory
with these in it:
* `$PACKAGE/package`: This contains the package metadata. As of now, it only
   includes the default extensions and the list of Haskell files in the package.
* `$PACKAGE/header`: This contains the compiler generated header files that are
   not looked at for code generation. As of now, these files are just copies of
   their original source files.
* `$PACKAGE/native.o`: The package compiled to native code, which a program
   that uses the package is linked with.

To generate a package, just compile a set of modules and pass `--pack`.

For example:
```sh
hazy Module.hs modules/ -o mypackage --pack
```
This will generate a package into a directory with the specified name.

The native object is made separately and kept in the package as `native.o`:
```sh
hazy Module.hs modules/ --native-object mypackage/native.o
```

To load a package, pass `--package $NAME` or `--package $PATH`. `--package` will
try to load a package from the system package directory if the argument doesn't
start with `./` or `/` (and `.\\`, full drives paths on Windows).

For example:
```sh
hazy --package pkg ... # system package
hazy --package ./mypackage ... # specific package
```
This causes of all of the packages modules to be added to the module list and,
when generating a full executable, the package's native object to be linked
into the final program.

As of now, compiled packages have to be manually moved to into system packages
folder (`$DIST/lib/hazy/packages`) to be easily loadable by `--package`.

By default hazy will load `hazy-internal` and `base` from it's system packages
directory. This can be disabled with `--bare` and `--bare-runtime` respectively.

# Extensions
Hazy implements original extensions alongside some GHC extensions.
Note that you can only toggle the only extensions that aren't fully backwards
compatible.

Each extension is meant to leave Haskell 2010 code meaning what it did, so
that only an extension that cannot do that has a pragma to turn it on or
off. Each section says whether its extension is toggleable, and why, where it
is not obvious. Brazy's own extensions were looked over for this on Dec 24:

* Strict functions, `!a -> b`, strict bindings, `x :: !Int`, rank-N
  arguments and levity on an argument, `~!s a -> b`, and lazy newtype
  fields, `newtype T = T (~Int)`: not toggleable. Each is written where
  Haskell 2010 has no type at all (a `!`, `~`, `~!s` or `forall` before a
  type in a signature), so no Haskell 2010 program is written that way.
  `forall` is a keyword in a type, as it has been in Hazy, so it cannot name
  a type variable.
* Bang patterns: toggleable, `BangPatterns`, on unless turned off. A `!`
  written straight before what follows it is a bang in a pattern, so with
  them on, `xs !n = ...` is a function `xs` with a bang pattern where the
  report would define `!`. With `NoBangPatterns`, or with `Haskell2010`, a
  `!` is always the operator. In an expression, a `!` is the operator
  however it is written, so `xs !1` is `xs ! 1` either way.
* Names and numbers that end in `#`: toggleable, `MagicHash`, off unless
  turned on, as in GHC. Without it, `x#y` and `3#4` are the operator `#`.
* Struct declarations: toggleable, `StructDeclarations`, off unless turned
  on. Without it, `struct T = ...` defines a function named `struct`.
* The region operators `\/` and `/\`: not toggleable. They are types, which
  `Control.Monad.ST.Region` exports, so they are in scope only where it is
  imported, and an operator of terms written the same is a program's own.
* ST arrows, `a -[s]> b`: toggleable, `Regions`, off unless turned on.
* Linear arrows, `a %1 -> b`: toggleable, `LinearTypes`, off unless turned
  on, since `%` is an operator that a program may define.
* Constrained generalisation: toggleable, `ConstrainedGeneralisation`, on
  unless turned off.
* Inline functions, `inline f`: toggleable, `InlineFunctions`, off unless
  turned on, since `inline` is a name a program may use.

## Major Extensions

### Levity Polymorphic Fields
* Pragma: `LevityPolymorphicFields`
* Toggleable: False, since Haskell 2010 has no `~!s` or `~` before a field

Fields can be parameterized by their strictness (also called levity). A field
can prefixed with `~!s` to signify that it has levity `s`. Here, `s` must have
kind `Levity`. The main elements of `Levity` are `Lazy` and `Strict` and
they correspond to lazy and strict fields.

For example, here's a pair that could be lazy or strict:
```haskell
import Data.Kind (Type, Levity, Strict, Lazy)

type Pair :: Levity -> Type -> Type -> Type
data Pair s a b = Pair ~!s a ~!s b

lazyPair :: a -> b -> Pair Lazy a b
lazyPair a b = Pair a b

strictPair :: a -> b -> Pair Strict a b
strictPair a b = Pair a b
```

Like GHC's levity polymorphism, when a constructor is called or pattern matched
against, all it's fields must have monomorphic levity variables.

Consider this example:
```haskell
polyPair :: a -> b -> Pair s a b
polyPair a b = Pair a b

idPair :: Pair s a b  -> Pair s a b
idPair p = p
```
Here, `polyPair` isn't legal because the compiler don't know the levity of `s`
for the constructor. However `idPair` is okay, because the constructors are
never called or pattern matched against.

This restriction is only applied when the type variable is unknown at runtime.
Since type class default methods are always inlined, a type class's type
variable is allowed to be levity polymorphic.

For example, this is legal:
```haskell
class IntPair s where
  intPair :: Pair s Int Int
  intPair = Pair 0 0

instance IntPair Lazy
instance IntPair Strict
```

A newtype's field is held as it is, so evaluating the newtype evaluates what
it holds. Written with `~`, as in `newtype Later = Later (~Int)`, the field is
held in a thunk instead, and the newtype can be evaluated while what it holds
is not: it is then a type of its own around its field, as a data type with one
lazy field is. A field written with `~!s` does the same, so one newtype gives a
lazy or a strict result:
```haskell
type Result :: Levity -> Type -> Type
newtype Result s a = Result ~!s a
```
In a data type, `~` is what a field with nothing written already is.

### Rank-N Arguments
* Toggleable: False, since Haskell 2010 has no `!`, `~!s` or `forall` before
  a parameter's type

These are GHC's `RankNTypes`: a function can take an argument that is itself
polymorphic, and use it at more than one type.
```haskell
pair :: (forall a. a -> a) -> (Int, Bool)
pair g = (g 1, g True)

pair id           -- (1, True)
pair (\x -> x)    -- (1, True)
pair not          -- refused: not only works on Bool
```
The argument's `forall` has to be written in a signature. It is not inferred.

An argument can need a class instead. This `n` is a number of any type:
```haskell
twice :: (forall a. Num a => a) -> (Int, Double)
twice n = (n + n, n)

twice 3           -- (6, 3.0)
```
Here `n` is worked out again at each use, because it is a different number at
each type.

An argument can also say how it is evaluated. `!` is evaluated before the
call, nothing is lazy, and `~!s` is whichever of the two the caller's `s` is:
```haskell
strictly :: !Int -> Int
lazily   :: Int -> Int
either'  :: ~!s Int -> Int
```

A type variable never stands for a polymorphic type, so `pair` itself cannot
go in a list or be given to `map`, and `pair $ id` is refused. Write `pair id`.

### Unboxed Types
* Module: `GHC.Exts`, and `Data.Kind` for `TYPE` and `Representation`
* Pragma: `MagicHash`, for names and numbers that end in `#`, and
  `StructDeclarations`, for `struct`
* Toggleable: True, both off unless turned on

*The types and kinds here are as described. In the code that is generated, a
`Double#` or a struct still goes in a block when it goes from one function to
another, and an `Int#` still has the tag that an `Int` has: K5 and K6 of
[ROADMAP.md](ROADMAP.md).*

An `Int#` is a 64-bit number and nothing else, and a `Double#` is a double. They
are never thunks and never pointers. `boxInt` and `unboxInt` go between `Int#`
and `Int`, and `boxDouble` and `unboxDouble` between `Double#` and `Double`:
```haskell
{-# LANGUAGE MagicHash #-}
import GHC.Exts

triangle :: !Int# -> Int#
triangle 0# = 0#
triangle n = n +# triangle (n -# 1#)

main = print (boxInt (triangle 4#))   -- 10
```
`3#` is an `Int#` and `2.5##` is a `Double#`. The operators are GHC's: `+#`,
`*#`, `<#`, and `+##`, `*##`, `<##`. A comparison gives a `Bool`.

#### Kinds

A type's kind says how its values are kept. `TYPE r` is the kind of the types
whose values are kept as `r`, and `Type` is `TYPE Boxed`:

| Type | Kind | A value is |
| - | - | - |
| `Int`, `[a]`, `a -> b` | `Type`, which is `TYPE Boxed` | a pointer, or a tagged word |
| `Int#` | `TYPE RawInt` | 64 bits, a number |
| `Double#` | `TYPE RawDouble` | 64 bits, a double |
| `struct Vec`, below | `TYPE (Fields RawDouble (Fields RawDouble NoFields))` | two doubles |

An ordinary type variable has kind `Type`, so it is never an `Int#`:
```haskell
share :: a -> (a, a)
share x = (x, x)

share 1#          -- refused: a is a Type, and Int# is a TYPE RawInt
numbers :: [Int#] -- refused, for the same reason
```
The kind is also what decides whether a value is reference counted. Only a
boxed one is.

#### Representation Polymorphism

A `forall` can bind a representation. `$` is an example. It never looks at the
`b`, so it works however a `b` is kept:
```haskell
import Data.Kind (Representation, TYPE)

($) :: forall (r :: Representation) a (b :: TYPE r). (a -> b) -> a -> b
f $ x = f x

boxInt (unboxInt $ 3)   -- b is an Int#
```
`error`, `throw`, `.` and `&` are the same. The representation has to be known
wherever a value is in hand: where it is bound to a name, given to a function
that takes it evaluated, or held in a field. A function that takes a value of
an unknown representation is refused:
```haskell
ignore :: forall (r :: Representation) (a :: TYPE r). !a -> Int
ignore x = 0      -- refused: how is x passed?
```
A representation is never inferred. One that nothing says is `Boxed`.

#### Strictness

An unboxed value is always evaluated, so it is always bound strictly. A
function takes one with `!`, a definition has `!` in its type, a `case` binds
one with a bang pattern, and a field of one is strict:
```haskell
half :: !Double# -> Double#
half x = x /## 2.0##

limit :: !Int#
limit = 100#

data Point = Point !Double# !Double#

bad :: Int# -> Int#    -- refused: x would be lazy
bad x = x
```
What a function gives needs no `!`.

#### Structs

A `struct` is its fields side by side, and nothing else. It has no block on the
heap. That is what makes it different from a `data` with the same fields:
```haskell
{-# LANGUAGE MagicHash, StructDeclarations #-}
import GHC.Exts

struct Vec = Vec {vx :: Double#, vy :: Double#}

plus :: !Vec -> !Vec -> Vec
plus (Vec a b) (Vec c d) = Vec (a +## c) (b +## d)
```
`plus` takes four doubles and gives back two. A struct has one constructor. Its
fields are always evaluated, so they need no `!`, and each can be an unboxed
type, another struct, or an ordinary type.

A struct is unboxed, so everything above holds of it: it is bound with `!`, and
`[Vec]` is refused. To put one in a list, hold it in a data type, as
`data Boxed = Boxed !Vec` does.

### Regions
* Module: `Control.Monad.ST.Region`
* Pragma: `Regions`, for ST arrows only
* Toggleable: True, off unless turned on. The region operators are types
  that the module exports, so they need no pragma

The state `s` of an `ST s a` action is a region: the places that the action
may touch. Regions are made of others with `r \/ s`, what `r` and `s` have
between them, and `r /\ s`, what they have in common, and the checker makes
two regions the same by Boolean unification, as Aith did: two regions are the
same if they have the same places whatever the regions that stand for
themselves are. So an action of `ST (r \/ s)` runs where the state is
`s \/ r` or `r \/ t \/ s`, and `ST (r \/ r)` is `ST r`. A region is a type
of kind `Type`, as the state is in GHC, and only regions written with the
operators are worked out this way, so code written for GHC's `ST` means what
it did.

`region` runs an action in a new region inside the one around it, and a
`Pointer r a` is a place in the region `r`, made with `new` and used with
`read`, `write` and `modify`. An action that touches a place is an action of
its region and whatever else, and a place cannot leave its region:

```haskell
import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

region :: (forall r. ST (r \/ s) a) -> ST s a
new :: a -> ST (r \/ s) (Pointer r a)
read :: Pointer r a -> ST (r \/ s) a

total :: Int -> ST s Int
total n = region (do
  p <- new 0
  mapM_ (\i -> modify p (+ i)) [1 .. n]
  read p)

leak :: ST s Int
leak = do
  p <- region (new 1) -- refused: the place would leave its region
  read p
```

With `{-# LANGUAGE Regions #-}`, `a -[s]> b` is an ST arrow, a function whose
result is an action in the region `s`: it is `a -> ST s b`. Freddy's sketch
had `get :: Int* [s] -[s]> Int` and `get x = *x`. The arrow is kept, since
`-[`, `]` and `>` are tokens Haskell already has, and a type cannot be written
with them without type operators named `-` and `>`. The pointer is `Pointer
s Int` instead of `Int* [s]`, since a type is applied before what it is given
in Haskell and `*` is the kind of types in GHC, and reading is the function
`read` instead of `*x`, since `(*x)` is a section. The `-[` of an arrow is a
`-` written straight before a `[` whose `]` has a `>` written straight after
it, so `x -[1] !! 0` is still an expression where the pragma is on.

A place is reference counted for now, as everything else is: a region is not
yet a block of memory that is given back whole where it ends.

### Inline Functions
* Pragma: `InlineFunctions`
* Toggleable: True, off unless turned on

A function at the top of a module may be declared inline, on a line of its
own as a fixity is declared. It is then put where it is used, in every
module, before the program is compiled any further, and is not in the
program that runs: the LLVM of a program has no definition of it. A use
that gives it every argument is a call of the function written where it
is called; one that gives it fewer is that function, written where it is
used. One that requires something is given its evidence where it is used.

```haskell
{-# LANGUAGE InlineFunctions #-}

inline square, sumSquares

square :: Int -> Int
square x = x * x

sumSquares :: Int -> Int -> Int
sumSquares a b = square a + square b
```

An inline function may use other inline functions. One that would be put
inside itself, by using itself or another inline function that uses it, is
refused, even where it is not used, and so is an inline declaration of
anything that is not defined at the top of the module. Where the extension
is on, `inline` is a keyword only before a variable's name. This is a step
towards inline functions as a level of the kind system, as Aith had them:
see the roadmap.

### Extended Local Declarations
* Pragma: `ExtendedLocalDeclarations`
* Toggleable: False

Local `let` and `where` can include import, data, class and instance
declarations.

For example this code is now possible:
```haskell
sortBy :: forall a. (a -> a -> Ordering) -> [a] -> [a]
sortBy by = map runBy . sort . map By where
  import Data.List (sort)
  newtype By = By { runBy :: a }
  instance Eq By where
    a == b
      | EQ <- compare a b = True
      | otherwise = False
  instance Ord By where
    compare (By a) (By b) = by a b
```

### Mutually Recursive Modules
* Pragma: N/A

Mutually recursive modules are natively supported. No `.hs-boot` files are
required. Even binding group generalization occurs mutually recursive modules.

For example, this set of modules are legal:
```haskell
module A where
import B
x = y
```
```haskell
module B where
import A
y = x
```

## Minor Extensions

### Constructor Fields
* Pragma: `ConstructorFields`
* Toggleable: True

This is Hazy's take on `DisambiguateRecordFields`. This extension causes
constructor fields to be associated to the constructor and thus may be accessed
without needing to import said fields.

For example, this would now be valid:
```haskell
module A (Point (Point)) where

data Point = Point { x, y :: Int }
```
```haskell
module B where
import A (Point (Point))

construct = Point { x = 1, y = 2 }
```

This extension applies per constructor, so even modules that have this extension
disabled are still affected.

Additionaly, the `CONSTRUCTORFIELDS` pragma can enable this per constructor.

```haskell
data Multiple = Single Int | Many { x, y :: Int }

{-# ConstructorFields Many #-}
```

### Unordered Fields
* Pragma: `UnorderedRecords`
* Toggleable: True

This causes record declaration is this module to be unordered. This means
that they cannot be accessed with order dependent pattern matching.

Consider this example:
```haskell
data Point = Point { x, y :: Double }

dot (Point x y) = x + y -- #1
dot' Point {x, y} = x + y -- #2
```
Here, #1 is order dependent so it would be rejected while #2 is order independent
so it would be accepted.

This extension applies per constructor, so even modules that have this extension
disabled are still affected.

Additionaly, the `UNORDEREDRECORDS` pragma can enable this per constructor.

For example:
```haskell
data Multiple = Single Int | Many { x, y :: Int }

{-# UnorderedRecords Many #-}
```

### Stable Imports
* Pragma: `StableImports`
* Toggleable: True

This extension requires this property to hold:

    Your imported modules may freely add new symbols without causing overlapping symbols.

This boils down to requiring all imports either use import lists or non
overlapping qualified imports.

Consider this example:
```haskell
import A                -- #1
import B (x, Y(..))     -- #2
import qualified C      -- #3
import qualified D      -- #4
import qualified E as D -- #5
```

Import #1 is rejected because it imports everything. Import #4, #5 are rejected
because they overlap with import lists. Import #2 is okay because it uses an
import list. Import #3 is okay because it's the only qualified module in it's
namespace.

Note that exporting new constructors is considered an API break, so importing
all constructors of a type is still allowed.

This can be disabled with `{-# LANGUAGE NoStableImports #-}` or
`{-# LANGUAGE Haskell2010 #-}`.

### Of Guard Blocks
* Pragma: `OfGuardBlocks`
* Toggleable: False

Guard blocks for functions and multiway if blocks may use the `of` keyword
instead of `|`. This simply treats the block as newline intended statement.

Consider this example:
```haskell
addFail maybe1 maybe2
  | Just value1 <- maybe1
    Just value2 <- maybe2
  = value1 + value2 
  | otherwise = 0
```

This may be written like:
```haskell
addFail maybe1 maybe2
  of
    Just value1 <- maybe1
    Just value2 <- maybe2
    value1 + value2
  of
    0
```

### Extended Function Bindings 
* Pragma: `ExtendedFunctionBindings`
* Toggleable: False

Function bindings are not requried to be contiguous and they may have different
number of clauses.

For example, this is legal:
```haskell
notJust (Just bool) = Just (not bool)
id x = x
notJust = id
```

Here, both `notJust` are combined into a single function and the second case
of `notJust` is eta expanded.

### Extended Import Declarations
* Pragma: `ExtendedImportDeclarations`
* Toggleable: False

Import declarations may appear anywhere inside a module.

### Permissive Updates
* Pragma: `PermissiveUpdates`
* Toggleable: True

This changes the behavior of record updates. Normally in Haskell 2010, when
update matches on a constructor that doesn't have all the selections the result
is bottom. With permissive updates, any missing selections are ignored.

Consider this example:
```haskell
data X = A { x :: Int } | B { y :: Char }

updated =
  let base = A { x = 1 }
  in base { y = 'a' }
```

With permissive updates off, `updated` would be bottom. With permissive updates,
on, `updated` would be `A { x = 1 }`.

### Hygienic Hiding
* Pragma: `HygienicHiding`
* Toggeable: `True`

Haskell 2010 specifics that `hiding` declarations that hide a type constructor
must also hide data constructors. This is counter intuitive to what one would
expect. With hygienic hiding enabled, hazy instead only hides the type
constructor.

For example:
```haskell
import Prelude hiding ( Just )
```

Will hide the `Just` constructor in Haskell 2010, but this wouldn't hide
anything with hygienic hiding enabled.

Hiding constructors now has to properly mirror the explicit import list syntax:
```haskell
import Prelude hiding ( Maybe (Just) )
```

### Constrained Generalisation
* Pragma: `ConstrainedGeneralisation`
* Toggleable: True

As the Haskell report has it, a function with no signature is generalized
over the types that something is required of, so a local `increment x = x +
1` can be used at both `Int` and `Double`. This is on unless turned off. With
`{-# LANGUAGE NoConstrainedGeneralisation #-}`, such a definition is of one
type, as a definition that is not a function already is under the
monomorphism restriction: a local one is of the type its uses say, and one at
the top of a module is defaulted where it is, as `x = 1 + 2` is. What
requires nothing is still generalized, and a signature still makes a
definition as general as it says:

```haskell
{-# LANGUAGE NoConstrainedGeneralisation #-}

add x y = x + y -- Integer -> Integer -> Integer, by defaulting
twice f x = f (f x) -- (a -> a) -> a -> a, as before

main = do
  let increment x = x + 1
  print (increment (1 :: Int)) -- increment is Int -> Int
```

## GHC Extensions
### Scoped Type Variables
* Pragma: `ScopedTypeVariables`
* Toggleable: False

Hazy only implements the scoped type variables with type signaturues.
It does not implement pattern type signatures.

### Polymorphic Components
* Pragma: `PolymorphicComponents`

This is a subset of GHC's `RankNTypes`.

Planned.

### GADTs
Pragma: `GADTs`

A type can be declared with `where`, each constructor given with its whole
type. A constructor may make the type at arguments of its own choosing, and
matching on it then tells what the type variables of what was matched are,
for the branch the match leads to:

```haskell
data Expr a where
  Number :: Int -> Expr Int
  If :: Expr Bool -> Expr a -> Expr a -> Expr a

eval :: Expr a -> a
eval (Number n) = n
eval (If c t e) = if eval c then eval t else eval e
```

What is not there yet:

* A constructor that requires something of its types (`Show a => a -> T`).
* Records in a type declared with `where`, and deriving for one.
* The type of what is matched has to be known where it is matched, from a
  signature. Hazy does not work it out from the branches.
* A type variable that a constructor hides is taken for an unknown type, so a
  program that lets one get out is not refused.
* A branch that can never be reached is not refused either.

### Implicit Prelude
* Pragma `ImplicitPrelude`
* Toggleable: True

The implicit prelude can be turn off like in GHC. This has the same effect of
as `import Prelude()`.

### Postfix Operators
* Pragma: `PostfixOperators`
* Toggleable: True

A left section `(e !)` is the operator called on `e`, `(!) e`, as with GHC's
`PostfixOperators`, so an operator of one argument can be written after what
it takes. This is on unless turned off. With `NoPostfixOperators`, or with
`Haskell2010`, a left section is `\y -> e ! y`, as the report has it, with
`e` worked out once for every call.

### Bang Patterns
* Pragma: `BangPatterns`
* Toggleable: True

A pattern written `!p` is matched strictly, as with GHC's `BangPatterns`. A
`!` is a bang when it is written straight before what follows it, and not
straight after what comes before it. This is on unless turned off; with
`NoBangPatterns`, or with `Haskell2010`, every `!` is the operator, so that
`xs !n = xs !! n` defines `!`, as the report has it. In an expression, a `!`
is the operator however it is written, whether bang patterns are on or not.
A `!` before a type, as in a strict field, is read the same either way.

### Linear Types
* Pragma: `LinearTypes`
* Toggleable: True, off unless turned on

A function whose signature has an arrow written `a %1 -> b`, as in GHC, is
linear in that parameter: each of its clauses has to use the parameter
exactly once, in each branch. This is checked and is all there is to it:
the arrow is any other arrow to the rest of the compiler, so the code that
is made is what it would be without the `%1`. Linear types are not
uniqueness types: a linear function promises how it uses what it is given,
and says nothing of whether anything else holds it, so nothing is reused
on the strength of it.

```haskell
{-# LANGUAGE LinearTypes #-}

data Pair a b = Pair a b

swap :: Pair a b %1 -> Pair b a
swap (Pair x y) = Pair y x

dup :: a %1 -> (a, a)
dup x = (x, x) -- refused: x is used twice
```

The check is a focused one, made of the syntax of each module. A linear
parameter is used once where it is what a branch gives, what a constructor
is given, what a case takes apart (and what its pattern names is linear in
turn), or what a function is given whose signature in the same module is
linear in that parameter, or a parameter of the function whose type is such
a function. A pattern of a linear parameter may take it apart, but has to
name all it holds: `_`, `~p` and `x@p` are refused. Anything else is taken
as a use that may be more than once, and refused: a lambda, a local
definition, a guard, a do block, a comprehension, a record update, a
function imported from another module or not known to be linear (such as
`+`), and a chain of more than two operands with an operator that is not a
constructor. Multiplicity polymorphism, `%m ->`, linear fields of
constructors written with `%1`, and the methods of classes and instances
are not checked; see the roadmap for what is left.

### Lambda Case
* Pragma: `LambdaCase`
* Toggleable: False

Lambda case syntax is supported.

### MultiwayIf
* Pragma: `MultiwayIf`
* Toggleable: False

Multiway if syntax is supported.

### Empty Case
* Pragma: `EmptyCase`
* Toggleable: False

Empty case syntax is supported.

### Data Kinds
* Pragma: `DataKinds`
* Toggleable: False

Data kinds are supported. However, The scope of constructors does not pollude
the scope of types. This means that type level data constructors must be ticked.

If you want unticked operators, it's recommended you use type synonyms.
```haskell
data Lifted = A | B

type A = 'A
type B = 'B
```

Additionally, types have two universe levels: `type Small` and `type Large`.
Large types cannot be abstracted over or used in data types.

Consider this example:
```haskell
type BoolList = '[ 'True, 'False ] -- #1
type TypeList = '[ Int, Char ] -- #2
```

Here, #1 is okay because it's a just a lifted list of booleans.
However, #2 is a illegal because lists expect their elements to be `Type`s and
`Type` is not a `Type`.


### TypeOperators
* Pragma: `TypeOperators`
* Toggleable: False

A type may be named by an operator, a constructor's symbol such as `:+:` or a
variable's such as `+`, and declared with it written between its two parameters
or alone in brackets: `data a :+: b`, `type (+) a b`. Written between two types,
it binds as a fixity declaration in its module says of the operator written the
same. Ticked infix constructors are supported too, for `DataKinds`. In an import
or export list, a type operator named by a variable's symbol has `type` written
before it, `type (+)`, as `ExplicitNamespaces` has it.

### NamedFieldPuns
* Pragma: `NamedFieldPuns`
* Toggleable: False

Named field pun syntax is supported.

### MultilineStrings
* Pragma: `MultilineStrings`
* Toggleable: False

Multiline strings are supported.

### StandaloneDeriving
* Pragma: `StandaloneDeriving`
* Toggleable: False

Standard alone deriving is supported. A `deriving` clause on a type is taken
as the standalone declaration for each class it names, requiring that class
of each parameter of the type that it can be asked of.

# Deviations:
## Bugs
These are deviations that will are planned to get fixed at some point.

### Deriving clauses require the class of every parameter that is a type of values

A `deriving` clause is taken as `deriving instance` with the class required
of each of the type's parameters whose kind is the kind the class takes. So
nothing is required of a parameter that stands for a type that takes
arguments, or for something that is not a type of values at all. But the
class is required of a parameter that is the type of nothing the value
holds, which Haskell would not require. For that, write the
`deriving instance` out with what it requires.

## Intentional
These are deviations that are unlikely to be fixed in the the near future.

### No orphan instances
Hazy does not support orphan instances. All instance declarations must have
either the class or the data instance in the same module.

### `Int` is 63 bits
An `Int` is kept unboxed in a machine word beside a tag bit, so it has 63
bits where GHC's has 64. The report asks for at least 30. Only programs that
reach past 63 bits, or print `maxBound :: Int`, see the difference. `Int64`
has all 64.


# Copyright
Copyright © 2026 Freddy Angel Cubas "superstar64"

The compiler and other components are licensed under GPL3 only unless otherwise
specified. See `LICENSE` for more information. The standard library, and the
runtime(everything under the `library` and `runtime` subdirectories) are
licensed under the Boost License.

Any code generated by the compiler follows the license of the input source code.
This includes snippets inserted by compiler.