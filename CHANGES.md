# Changes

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
