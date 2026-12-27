# Changes

## Unreleased

### Changed

- **Scheme parameters are uncurried, and part of the scheme's context,** as Freddy meant them. `f :: forall a. (Num a, x :: a, y :: a). a` requires `Num a` and names `x` and `y` in one context: it is one function of the evidence and both parameters, and `f 1 2` is one call, where the evidence is solved and the parameters are given by position. `f 1` alone, or `f` as an ordinary function, is an error (`SchemeParameters`). A scheme with parameters can be an argument's or a field's type; what is given there is a lambda of the parameters, a name whose scheme names as many, or an `if` of such names. A curried function given there is an error (`SchemeParameters`).

### Fixed

- A strict local that reaches itself through a function, even one defined inside its own right-hand side, is refused when it is compiled. Only a strict local that is itself a lambda or a function with arguments may use itself.
- A definition can name arguments past a `forall` on the right of an arrow, as in `g :: Int -> forall a. Show a => a -> String; g n x = ...`. In a function with several clauses, only the last may have patterns that can fail, or guards, past the `forall`.
- Every strict parameter is bound by value, also in instance methods, class defaults, local functions, lambdas passed or returned, and `\case`. A parameter with a levity of its own, `f :: ~!s Int -> Int`, stays lazy.
- Compiling a program checks every declaration of its own modules, as `--check` does, so a type nobody uses can no longer hide a kind error.
- A parse error names each expected token once.
- A place made with `new` belongs to the whole region of the action that makes it: `new :: a -> ST s (Pointer s a)`. Before, it could belong to `Nowhere`, so `runST (new 1) :: Pointer Nowhere Int` slipped out of `runST`, and two `runST`s could write and read it.
- A class over regions is solved for the region in its simplest form, so `Action (Not Everywhere)` uses the instance for `Nowhere`. If the region still has unknowns, the class waits until they are worked out, so the order things are checked in can no longer change whether a program is accepted. An instance for a region built with `\/`, `/\`, `<+>` or `Not`, such as `instance Action (Not s)`, is refused (`RegionInstance`), because it would overlap the instances for `Nowhere` and `Everywhere`.
- A constraint error says "satisfy", where it said "satify".

### Known gaps

- Uniqueness types and specialising by levity are not built.

## 0.2.0.0

### New in the language

- **Unboxed values:** `Int#` and `Double#` are kept as their bits, and a `struct` is its fields side by side with no block on the heap. The kind of a type says how its values are kept, and a function can be polymorphic in it. `[Int#]` was accepted before and is now refused.
- **Strict bindings:** one set of rules for locals, records, class defaults and fields with a levity. A strict binding that needs itself is an error when it is compiled.
- **Rank-N types:** arguments can be polymorphic or strict, a `forall` can go wherever a type does, and Quick Look finds impredicative instantiations. Fields with a `forall` work in every ordinary use.
- **Anonymous newtypes and scheme parameters,** two experiments that are off unless turned on.
- **GADTs:** equality constraints in signatures, `deriving` for constructors with a context, and warnings for branches that cannot be reached.
- **Regions:** false, true, not and exclusive or can be written, ST arrows are built in, and the memory of a region is freed together.
- **Linear types:** the type checker counts uses, with multiplicities such as `%1`, `%m` and `%(MultMul m n)`.

### Faster

- The library builds in about a minute and a half on four cores. It took 19 minutes.
- Five measured programs run 5 to 14% fewer instructions.

### Building from source

- GHC 9.14.1 works. A bug in it stopped the build before.

### Known gaps

- A strict local that reaches itself through a local function is not refused, and loops when it runs.
- In `g :: Int -> forall a. Show a => a -> String`, a definition cannot name the argument after the `forall` on its left-hand side.
- Uniqueness types and specialising by levity are not built.

## 0.1.0.0

The first release.
