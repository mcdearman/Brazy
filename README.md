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
release goes out with those two. Its notes are what [CHANGES.md](CHANGES.md)
has for the version.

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

Compiling a program, natively or with `--run-axcut`, checks every declaration
of its own modules, as `--check` does, whether the program uses it or not. A
type that nothing uses is refused if it has a kind error, and so is a field
such as `!(forall x. !x)`. The packages it uses were checked when they were
packed.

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
* `$PACKAGE/native`: The package compiled to native code, which a program
   that uses the package is linked with. It holds an object for each module and
   the file `objects`, which lists them.

To generate a package, just compile a set of modules and pass `--pack`.

For example:
```sh
hazy Module.hs modules/ -o mypackage --pack
```
This will generate a package into a directory with the specified name.

The native code is made separately and kept in the package as `native`:
```sh
hazy Module.hs modules/ --native-object mypackage/native
```
Each module is compiled by itself, and as many at once as the machine has
processors. Modules that import each other are no exception.

To load a package, pass `--package $NAME` or `--package $PATH`. `--package` will
try to load a package from the system package directory if the argument doesn't
start with `./` or `/` (and `.\\`, full drives paths on Windows).

For example:
```sh
hazy --package pkg ... # system package
hazy --package ./mypackage ... # specific package
```
This causes of all of the packages modules to be added to the module list and,
when generating a full executable, the package's native objects to be linked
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
  arguments and levity on an argument, `~!s a -> b`, types with a `forall`
  of their own wherever a type goes, anonymous newtypes, `newtype t`, and
  lazy newtype fields, `newtype T = T (~Int)`: not toggleable. Each is
  written where Haskell 2010 has no type or expression at all (a `!`, `~`,
  `~!s` or `forall` before a type in a signature, or the keyword `newtype`
  in a type, an expression or a pattern), so no Haskell 2010 program is
  written that way. `forall` is a keyword only in a type, as in GHC, so it
  cannot name a type variable; as a term it is an ordinary name
  (`let forall = 3`), since Haskell 2010 reserves it nowhere.
* Scheme parameters, `f :: (x :: Int). Int`: toggleable,
  `SchemeParameters`, off unless turned on.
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
* The regions `\/`, `/\`, `<+>`, `Not`, `Nowhere` and `Everywhere`: not
  toggleable. They are types, which `Control.Monad.ST.Region` exports, so
  they are in scope only where it is imported, and an operator of terms
  written the same is a program's own.
* ST arrows, `a -[s]> b`: toggleable, `Regions`, off unless turned on.
* Linear types, `a %1 -> b`, `a %m -> b`, `a %Many -> b` and `a ⊸ b`:
  toggleable, `LinearTypes`, off unless turned on, since `%` is an operator
  that a program may define. Without it, arrows are plain and nothing is
  counted.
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

A strict function is one of these: `!a -> b` is a function whose
parameter's scheme is `a` at the strict levity, so strictness is something
a parameter's scheme says, as Freddy proposed, and not a type of its own.

Where a function is found at one type and wanted at another, it is checked
as practical type inference for arbitrary-rank types checks it, deeply:
what a function gives is compared the same way round, and what it is given
the other way round. A function whose parameter has a `forall` can be used
where its parameter is wanted at a more general scheme, or at a type.

A strict function and a lazy one are different types, either way round:
`map strictF xs` is refused, as Freddy put it, "the types don't match".
The error says so and suggests a lambda, `\x -> strictF x`, which is a
lazy function that calls the strict one, and evaluates the element only
when it is applied. A lambda or a `\case` is strict or lazy as the type it is
checked against says. One bound with no signature is worked out from itself
alone, and is lazy:
```haskell
strictF :: !Int -> Int
strictF x = x + 1

lists :: (forall a. [a] -> [a]) -> Int
lists f = length (f [1, 2, 3]) + length (f "ab")

identities :: ((forall a. a -> a) -> Int) -> Int
identities h = h id

main = do
  print (map (\x -> strictF x) [1, 2])               -- [2,3]
  print (length (map (\x -> strictF x) [undefined])) -- 1: nothing is evaluated
  print (identities lists)                           -- 5
```
A type that is not yet known to be a function is made the type found, so
nothing is put around an expression unless a function type is known on
both sides. As with GHC's old deep subsumption, a function made to fit a
more polymorphic parameter is a value even if the one it calls is bottom,
so `seq` can tell them apart.

A type may have a `forall` of its own wherever a type goes, not only in a
parameter: after an arrow, and in brackets as what a type is given. A
function that gives one is taken at types where it is given more, and an
expression wanted at one is checked whatever its variables are. Type
variables may stand for such types, as GHC's Quick Look lets them,
without a pragma:
```haskell
ids :: [forall a. a -> a]
ids = [id, \x -> x]

choose :: Int -> forall a. a -> a
choose _ = id

main = do
  print (pair $ id)                     -- (1,True)
  print (map pair [id, \x -> x])        -- [(1,True),(1,True)]
  print (head ids 3, head ids True)     -- (3,True)
  print (length (id : ids))             -- 3
  print (choose 1 'c')                  -- 'c'
```
Before a call's arguments are checked, those that are variables are looked
at for their types, and so is the type the call is wanted at, so a type
variable that has to be polymorphic is known to be before the arguments
that need it are checked (Quick Look). A field written
`T (forall a. a -> a)` is still a polymorphic field (see "Polymorphic
Components").

A definition may bind parameters past such a `forall`, in a clause or in a
lambda, and the `forall`'s constraints are given there:
```haskell
shown :: Int -> forall a. Show a => a -> String
shown n x = show n ++ show x

main = putStrLn (shown 1 True)          -- 1True
```
The rest of such a clause is matched only after the clause has been chosen
by its patterns before the `forall`. So only the last clause of a function may
have patterns past the `forall` that can fail, or guards. Another clause that
has them is refused (`ClausePastForall`); a `case` inside one clause does the
same job.

### Anonymous Newtypes
* Toggleable: False, since `newtype` is a keyword that no Haskell 2010
  expression, pattern or type holds

As in QML, which Aith implemented, `newtype t` is a type of its own around
`t`: it is made with `newtype e` and taken apart with the pattern
`newtype p`, and nothing of it is left when the program runs. What it holds
may have a `forall`, which is first-class polymorphism with nothing for the
checker to guess, or an `exists`, which hides the types it names:
```haskell
type Identity = newtype (forall a. a -> a)

pair :: Identity -> (Int, Bool)
pair (newtype f) = (f 1, f True)

ids :: [Identity]
ids = [newtype id, newtype (\x -> x)]

type Counter = newtype (exists s. (s, s -> s, s -> Int))

counters :: [Counter]
counters = [newtype (0 :: Int, (+ 1), id), newtype ("", ('x' :), length)]

run :: Counter -> Int
run (newtype (start, step, out)) = out (step (step start))
```
The newtype that is made is the one the context wants (a signature, a
field, or `newtype (e :: forall a. t)`); where nothing says, it is around
the type found, with nothing generalised. What an existential hides may
not leave the match that opens it, and a `let` binding cannot open one.

### Scheme Parameters
* Pragma: `SchemeParameters`
* Toggleable: True, off unless turned on: an experiment of Freddy's, though
  no Haskell 2010 program reads differently

A signature may name parameters in its context, as Freddy proposed. They
are the function's first parameters, after the evidence for the context,
and its definition binds them by name:
```haskell
{-# LANGUAGE SchemeParameters #-}
f :: forall a. (Num a, x :: a, y :: a). a
f = x + y

g :: (n :: !Int, h :: forall b. b -> b). (Int, Bool)
g = (h n, h True)

scale :: (factor :: Int). Int -> Int
scale z = factor * z

main = print (f 1 2 :: Int, g 3 id, map (scale 10) [1, 2, 3])
```
Callers give them in order, as ordinary arguments. Each has a scheme of its
own, so a parameter may be strict, polymorphic or at a levity. The context
ends with `.` or `=>`. A class's default definition binds them by name; an
instance takes them as ordinary parameters.

### Strict Bindings
* Toggleable: False, since Haskell 2010 has no `!` before the type in a
  signature

A definition whose signature starts with `!` is strict: it is evaluated where
it is bound, as a strict field is evaluated where its constructor is made.

```haskell
limit :: !Int
limit = 100

sumTo :: Int -> Int
sumTo n =
  let total :: !Int
      total = sum [1 .. n]
   in total
```

#### Rules for strict definitions

Because a strict definition is evaluated where it is bound, what it may be is
limited:

- At the top of a module it must already be a value: a lambda, a function
  written with its arguments, a literal of a built-in type, or a constructor
  with a value in each strict field (lazy fields may hold anything). This
  holds for record syntax as for positional arguments, field by field.
  `x :: !Int; x = 1` is fine; `x = y`, `x = x` and `x = length []` are not.
- In a `let` or a `where`, a strict definition may use the others of its
  group, but it may not get back to itself through them, not even through
  the body of a function it calls. `let x :: !Int; x = x` is refused at
  compile time, and so are a cycle through other definitions, lazy ones
  included, and `a :: !Int; a = f 0; f k = a + k`. Only a strict definition
  that is itself a lambda or a function with arguments may use itself, as
  `count :: !(Int -> Int); count k = ... count (k - 1)` does. Lazy
  definitions may use each other as they like. Strict locals are evaluated
  when the `let` is entered, each after the definitions it uses, whatever
  order they are written in.
- Where the levity is a variable, as with `~!s` in a class's default, the
  strict rules apply, since it may turn out strict:

```haskell
class L s where
  a :: ~!s Int -> Int
  a x =
    let y :: ~!s Int
        y = x
        -- z :: ~!s Int
        -- z = z      -- refused: a strict definition cannot use itself
     in y
```

- A class's default may also pass something to a function of type
  `~!s a -> b` at the class's levity `s`; each instance evaluates it first if
  its `s` is `Strict`.
- A field whose type requires something, such as `forall a. Num a => a`, is
  held as a function of its evidence, which is always a value. `!` on it is
  accepted and changes nothing, as in GHC; `~!s` on it is refused.

#### What strictness buys

A strict binder never holds a thunk. A function of type `!a -> b` is always
given its argument evaluated, by the caller, so inside the function the
parameter is a plain value: it is never checked or forced where it is used.
A strict local definition is evaluated when its `let` or `where` is entered
and bound to its value, not made as a thunk and forced. With `--debug-sequent`
such a binder shows as `!x` and no `force` of it appears.

```haskell
choose :: !Int -> Int -> Int
choose a n = if n == 0 then a else if n > 5 then 0 else choose a (n - 1)
-- @Main.choose.direct = fun(!a, !c; d). ... <a | d> ...   (no force of a)
```

This holds of a strict parameter wherever its function is: in a method of an
instance, in a class's default, in a lambda given to a function or given back
by one, in a lambda bound in a `let` or a `where`, and in a `\case`, which can
be a strict function as a lambda can. Each lambda's parameter is strict where the type it
is checked against says so. A class's default whose parameter is at the
class's levity, `m :: Choice s -> ~!s Int -> Int`, binds it by value in an
instance at `Strict` and lazily in one at `Lazy`. What still binds lazily is a
function whose parameter has a levity of its own, `f :: ~!s Int -> Int`: it is
one function for every levity, and some callers give it a thunk. A value of an
unboxed type is always bound by value, as its words (see "Unboxed Types").

### Unboxed Types
* Module: `GHC.Exts`, and `Data.Kind` for `TYPE` and `Representation`
* Pragma: `MagicHash`, for names and numbers that end in `#`, and
  `StructDeclarations`, for `struct`
* Toggleable: True, both off unless turned on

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
may touch. A region is a Boolean expression, and all of it can be written:

| Region | Boolean | Meaning |
| - | - | - |
| `r \/ s` | or | what `r` and `s` have between them (`infixr 2`) |
| `r /\ s` | and | what `r` and `s` have in common (`infixr 3`) |
| `r <+> s` | exclusive or | what is in one of `r` and `s` and not the other (`infixr 2`) |
| `Not r` | not | everything that is not in `r` |
| `Nowhere` | false | the empty region, of an action that touches nothing |
| `Everywhere` | true | the whole region |

The checker makes two regions the same by Boolean unification, as Aith did:
two regions are the same if they hold the same places whatever places their
region variables stand for. So an action of `ST (r \/ s)` runs where the
state is `s \/ r` or `r \/ t \/ s`, `ST (r \/ r)` is `ST r`, and the laws of
a Boolean algebra hold: `r /\ Not r` is `Nowhere`, `r \/ Not r` is
`Everywhere`, `Not (Not r)` is `r`, and `Not (r \/ s)` is `Not r /\ Not s`.
A region is of a kind of its own, `Region` (from `Data.Kind` or
`Control.Monad.ST.Region`). The operators take only regions and make one;
`ST`, `Pointer` and the ST arrow take one; and `ST Int a` or
`ST (Int \/ Bool) a` is a kind error. A region variable needs no kind
written, since its kind is found from where the variable is used, so code
written for GHC's `ST` means what it did. The cost is a type of your own whose
region parameter is mentioned by nothing the type holds. Such a parameter is
otherwise of kind `Type`, so it needs a kind signature:
```haskell
import Data.Kind (Region, Type)

type Counter :: Region -> Type
newtype Counter s = Counter Int
```
Only regions written with these operators are worked out by Boolean
unification.

An error shows a region the checker worked out in the same syntax, so a type
it shows can be written back as a signature. For example, it works out that
the action given to `apart` touches nothing of the pointer's region:

```haskell
within :: Pointer r a -> ST t b -> ST (r /\ t) b
nothing :: ST Nowhere ()
same :: ST x a -> ST x a -> ()

apart pointer action = same (within pointer action) nothing
-- apart :: Pointer r a -> ST (Not r /\ s) () -> ()
```

`Not` is a type constructor rather than Aith's `!r`, since a `!` where a type
starts is strictness. `Nowhere` and `Everywhere` are named as places rather
than `False` and `True`, which are constructors, and exclusive or is `<+>`,
the sum of the Boolean ring, which Aith wrote `(+)`. It binds as tightly as
`\/`, so `r <+> s \/ t` is `r <+> (s \/ t)`.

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
result is an action in the region `s`. It is the compiler's own type, as
`Pointer` is: the checker takes `a -[s]> b` to be the same as `a -> ST s b`,
so one is given wherever the other is wanted, and keeps it as it was
written, so an error shows `(a -[s]> ()) -> a -[s]> ()` and not the
function it stands for. Freddy's sketch had `get :: Int* [s] -[s]> Int` and
`get x = *x`. The arrow is kept, since `-[`, `]` and `>` are tokens Haskell
already has, and a type cannot be written with them without type operators
named `-` and `>`. The pointer is `Pointer s Int` instead of `Int* [s]`,
since a type is applied before what it is given in Haskell and `*` is the
kind of types in GHC, and reading is the function `read` instead of `*x`,
since `(*x)` is a section. The `-[` of an arrow is a `-` written straight
before a `[` whose `]` has a `>` written straight after it, so `x -[1] !! 0`
is still an expression where the pragma is on.

An ST arrow gives an action when it is applied, as Haskell's `ST` does; it
does not run its effects on application, as Aith's arrows did, since a lazy
program decides when an application is evaluated.

`Pointer r a` is a builtin type with no constructors. Its primitives have
the types that are safe, so no library code stands between a pointer and
the runtime, and two pointers are equal (`Eq`, a builtin instance) if they
are the one place; pointers of two regions cannot be compared.

A place made with `new` is reference counted, as everything else is. A
region can also have memory of its own: `arena` runs an action in a new
region, as `region` does, and gives it the region's memory, and `allocate`
makes a place there. When the action is over, all of the region's places
are given back together, and they are never counted: the types say that
nothing of the region can be part of what the action gives, so nothing
touches a place after that. Places that refer to each other, which counting
could never give back, are given back too.

```haskell
arena :: (forall r. Arena r -> ST (r \/ s) a) -> ST s a
allocate :: Arena r -> a -> ST (r \/ s) (Pointer r a)

total :: Int -> ST s Int
total n = arena (\memory -> do
  p <- allocate memory 0
  mapM_ (\i -> modify p (+ i)) [1 .. n]
  read p)
```

The memory is passed as a value, `Arena r`, because a place may belong to
any region the action can touch, an outer one too, and only the type says
which; types are gone when the program runs. The words of a region's places
are kept for regions that begin later rather than given back to the system,
since a thunk that captured a place may outlive the region (it can never
read the place, but giving it up looks at it). If the action throws, the
region never ends and its places are kept. The rest of Haskell stays
reference counted.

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
monomorphism restriction: it is of the type its uses say, in the
definition it is local to or, at the top of a module, in the whole module,
and only what they leave open is defaulted. So `x = 1 + 2` at the top of a
module is an `Int` if a function there uses it as one, as the report's
rule 2 has it. What requires nothing is still generalized, and a signature still makes a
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

A signature's `forall` brings its type variables into scope in the
definition. A pattern may have a signature too, `(x :: t)`, wherever a
pattern goes: a type variable in it that a `forall` brought into scope is
that one, and any other is the signature's own, which, unlike GHC's, is not
in scope in what follows.

### Polymorphic Components
* Toggleable: False, since Haskell 2010 has no `forall` in a field

A constructor's field may have a `forall` or a context of its own, as in
GHC's `RankNTypes`. Such a constructor is a function whose parameter has
the field's scheme, so it can be used unapplied, given fewer arguments
than it holds, or given to a higher-order function:
```haskell
data P = P (forall a. a -> a) (forall b. [b] -> Int)
newtype Id = Id (forall a. a -> a)
data N = N (forall a. Num a => a)

part :: (forall b. [b] -> Int) -> P
part = P id

ids = map Id [id, \x -> x]
nums = map N [1, 2]
```
A field with a context is held as a function of the evidence for it, so a
`!` on it changes nothing, and a levity, `~!s`, on it is refused. Selectors
and matches inside such a field give it the evidence it needs. `!(forall
x. !x)`, a strictness inside another, is refused.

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

A context may also say that two types are the same, `(a ~ b) =>`, in the
type of a function, a local binding, a class's method, an instance, an
annotation, or the scheme of an argument or a field. Where the function is
used the two are made the same; inside it they are known to be the same, as
they are in a branch that matches a constructor:

```haskell
increment :: (a ~ Int) => a -> Int
increment x = x + 1

class Collection c where
  summed :: (c ~ [Int]) => c -> Int

instance Collection [a] where
  summed = sum

instance ([a] ~ [Int]) => Combine (Box a) where ...
```

An equality needs no evidence, so nothing is passed for it when the program
runs. A class's own context cannot hold one (`class (a ~ Int) => C a`): a
class has one parameter, so it could only fix it to one type.

A branch that can never be reached, because its constructor makes the type at
something that cannot be the type of what is matched, is warned of, as GHC
warns of it:

```
Warning Main.hs:15:9 [UnreachableBranch] this branch can never be reached: no value of the type matched is made with this constructor
```

So is a signature whose equality constraints cannot hold, `(Int ~ Bool) =>`
(`[InaccessibleSignature]`). Warnings are said after `--check`, when a program
is compiled, and when a program run with `--run-axcut` ends.

Every class Hazy derives can be derived for a type with a constructor that
requires a class. `Show`, `Eq`, `Ord` and `Foldable` use the evidence the
value holds. `Read`, `Bounded`, `Enum`, `Ix`, `Functor` and `Traversable` make
values, so the instance has to have what the constructor requires: a `deriving`
clause requires it, and a standalone `deriving instance` has to say so.
Derived code does not make a value with a constructor that makes its type at
types of its own choosing, hides a type, or says two types are the same, and
`Functor` and `Traversable` are refused where a constructor requires something
of the last parameter:

```haskell
data Keyed k a where
  Keyed :: Ord k => k -> a -> Keyed k a
  deriving (Functor, Foldable, Traversable)   -- fine

data Shown a where
  Shown :: Show a => a -> Shown a
  deriving (Functor)                          -- refused: fmap could not give Show b
```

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

Every function's arrow has a multiplicity. A function written `a %1 -> b`
(or `a ⊸ b`, as GHC also writes it) is linear: it uses its argument exactly
once. A plain function, `a -> b`, is of multiplicity `Many`, and may use it
any number of times. A multiplicity may be a variable, `a %m -> b`, or
written with `Many`, `One` and `MultMul`, which `GHC.Types` exports as GHC's
module of that name does:

```haskell
{-# LANGUAGE LinearTypes #-}

import GHC.Types (MultMul)

data Pair a b = Pair a b

swap :: Pair a b %1 -> Pair b a
swap (Pair x y) = Pair y x

dup :: a %1 -> (a, a)
dup x = (x, x) -- refused: x is linear, and is used more than once

multiplicity :: a %x -> a
multiplicity x = x

compose :: (b %m -> c) -> (a %n -> b) -> a %(MultMul m n) -> c
compose f g x = f (g x)
```

The type checker counts the uses of linear names as it goes, as GHC's
Linear Haskell does. A name bound by a function's parameter is bound at the
arrow's multiplicity, and so is what its pattern names; what a `case` takes
apart is used as often as what its patterns name is; a local definition, in
`let` or `where`, is bound at a multiplicity worked out from its uses. A
name bound at `One` has to be used exactly once, in each branch of a `case`,
a conditional, guards or a function's clauses, and not inside anything that
may use it more than once: an argument of a function that is not linear in
it (`negate x`, `map (+ x) xs`), a guard, what comes after an action in a
`do` block, a comprehension, the record being updated in `r {f = e}`. A
pattern of what is linear has to keep all of it: `_`, `~p`, `x@p` and a
record pattern that leaves a field out are refused. A constructor is linear
in its fields, as in GHC; a constructor declared with its type may say a
field is not, `C :: a %Many -> T`, and where `LinearTypes` is on a field
declared there with a plain arrow is not linear, as in GHC. A class method's
signature says what each instance is linear in, and an imported function's
type says what it is.

A function may be used where one of a greater multiplicity is wanted: a
linear function, or a constructor, may be given to `map`. A function with no
signature is worked out to be as linear as it can be: `composed f g x = f (g
x)` is linear in `x` wherever `f` and `g` are linear, and can be given where
`(b %1 -> c) -> (a %1 -> b) -> a %1 -> c` is wanted.

Since a multiplicity is `One` or `Many` and nothing else, as Freddy limits
it, it is a Boolean, and multiplicities are worked out by Boolean
unification, as regions are: `One` is false, `Many` true, the product
`MultMul` is or, and that one multiplicity is at most another is that the
second is their product. So the checker takes what GHC's solver gives up
on. The program below compiles unchanged with GHC 9.12 and with Brazy;
Brazy runs it and prints `7`, and GHC 9.12.4 refuses it with "Couldn't
match type `n' with `m' arising from multiplicity of `x'":

```haskell
{-# LANGUAGE LinearTypes #-}
module Main where

import GHC.Types (MultMul)

compose :: (b %m -> c) -> (a %n -> b) -> a %(MultMul m n) -> c
compose f g x = f (g x)

main :: IO ()
main = print (compose (+ 1) (* 2) (3 :: Int))
```

GHC 9.12.4 also refuses `twice :: (a %m -> b) -> a %(MultMul m m) -> b`,
a function whose branches give its parameter to functions of different
multiplicities, `linearly = composed` for the `composed` above, and `map
swap ps` for the linear `swap`; Brazy takes them all. Freddy's own example,
`multiplicity` above, is one GHC 9.12.4 takes too.

`GHC.Types` also exports `MultMin` (the lesser of two multiplicities: and),
`MultXor` and `MultNot`, with which the checker writes some multiplicities
it works out, as it writes regions with `/\` and `Not`.

Nothing is made of a multiplicity once the program is checked: the code is
what it would be without them. Linear types are not uniqueness types: a
linear function promises how it uses what it is given, and says nothing of
whether anything else holds it, so nothing is reused on the strength of it.
See the roadmap, R1, for how it is done and what is left.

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
These are deviations that are planned to be fixed at some point.

None are known at the moment.

## Intentional
These are deviations that are unlikely to be fixed in the near future.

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