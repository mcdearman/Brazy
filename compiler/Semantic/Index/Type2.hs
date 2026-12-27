-- |
-- What a type constructor or class in a type can be: a declared one (an
-- "Semantic.Index.Type" index), a data constructor used as a type
-- ('Lifted'), or one of the builtin types and classes the compiler knows by
-- name. 'split' tells these three apart.
module Semantic.Index.Type2 where

import {-# SOURCE #-} qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Type as Type1
import Semantic.Scope (Environment ((:+)), Local)
import Prelude hiding (map, traverse)

data Index scope
  = Index !(Type1.Index scope)
  | Lifted !(Constructor.Index scope)
  | Bool
  | Char
  | ST
  | IO
  | RealWorld
  | -- | An anonymous newtype, @newtype t@, around the type it is given.
    AnonymousForall
  | -- | An anonymous newtype that hides types, @newtype (exists a. t)@,
    -- around the scheme of what it holds.
    AnonymousExists
  | -- | What a scheme with parameters gives, as in
    -- @forall a. (Num a, x :: a, y :: a). a@, around the function of its
    -- parameters that it would be if they were written with arrows, here
    -- @a -> a -> a@: so many of its arrows are its parameters, which are
    -- given all at once. It is not a function type, so it is never given
    -- them one at a time.
    Parameters !Int
  | Arrow
  | -- | The type of an ST arrow, @a -[s]> b@: a function whose result is an
    -- action in the region @s@, which the checker takes to be the same as
    -- @a -> ST s b@. It is kept as it was written, so that it is shown so.
    STArrow
  | List
  | NonEmpty
  | Tuple !Int
  | Integer
  | Int
  | Ordering
  | Ratio
  | Float
  | Double
  | -- | @Int#@: an @Int@ that is always evaluated.
    UnboxedInt
  | -- | @Double#@: a @Double@ that is always evaluated.
    UnboxedDouble
  | Int8
  | Int16
  | Int32
  | Int64
  | Word
  | Word8
  | Word16
  | Word32
  | Word64
  | Ptr
  | FunPtr
  | -- | @Pointer r a@: a place in the region @r@ that holds an @a@.
    Pointer
  | Num
  | Enum
  | Bounded
  | Eq
  | Ord
  | Real
  | Integral
  | Ix
  | Fractional
  | Floating
  | RealFrac
  | RealFloat
  | Functor
  | Foldable
  | Traversable
  | Applicative
  | Monad
  | MonadFail
  | Semigroup
  | Monoid
  | Show
  | Read
  | Lazy
  | Strict
  | Every
  | -- | How the values of a type are kept, as its kind says: @TYPE Boxed@,
    -- which is @Type@, is of the types whose values are pointers that are
    -- counted, or whole numbers and characters kept in a tagged word.
    Boxed
  | -- | A value is a machine word with no tag, as an @Int#@ is.
    RawInt
  | -- | A value is the 64 bits of a double, as a @Double#@ is.
    RawDouble
  | -- | A value is that of a struct with no fields: nothing.
    NoFields
  | -- | @Fields r s@: a value is that of a struct whose first field is kept
    -- as @r@ and the rest of whose fields as @s@, side by side.
    Fields
  | -- | @Kept r@: a levity, of something that is always evaluated because it
    -- is kept as @r@ and @r@ is not 'Boxed'. Nothing that is checked has it:
    -- it is what the checker writes for Core in the place of 'Strict', which
    -- says that something is evaluated and boxed (see
    -- "Core.Representation").
    Kept
  | -- | @r \\/ s@: what regions @r@ and @s@ have between them. A region is
    -- a set of places that state is kept in, and the state @s@ of an
    -- @ST s@ action is the region it may touch. A region is a type, as the
    -- state is in GHC, and regions made with these operators are worked out
    -- by Boolean unification (see "Semantic.Unify.Region").
    RegionJoin
  | -- | @r /\\ s@: what @r@ and @s@ have in common.
    RegionMeet
  | -- | @r <+> s@: what one of two regions has and the other does not.
    RegionXor
  | -- | @Not r@: everything that is not in @r@.
    RegionNot
  | -- | @Nowhere@: the region with nothing in it, of an action that touches
    -- no state. It is false, as a Boolean expression.
    RegionNone
  | -- | @Everywhere@: the region with everything in it. It is true, as a
    -- Boolean expression.
    RegionAll
  | -- | @One@: the multiplicity of a linear function, which uses its
    -- argument exactly once. A multiplicity is of the kind @Multiplicity@,
    -- which has only @One@ and @Many@ in it, so it is a Boolean: @One@ is
    -- false and @Many@ is true, and multiplicities are made the same by
    -- Boolean unification (see "Semantic.Unify.Region").
    MultiplicityOne
  | -- | @Many@: the multiplicity of a plain function, @a -> b@. It is true.
    MultiplicityMany
  | -- | @MultMul m n@: the product of two multiplicities, which is @One@ only
    -- if both are, so it is their Boolean or.
    MultiplicityJoin
  | -- | @MultMin m n@: the lesser of two multiplicities, their Boolean and.
    MultiplicityMeet
  | -- | @MultXor m n@: the exclusive or of two multiplicities.
    MultiplicityXor
  | -- | @MultNot m@: the other multiplicity.
    MultiplicityNot
  deriving (Show, Eq, Ord)

data Split scope
  = Normal !(Type1.Index scope)
  | Constructor !(Constructor.Index scope)
  | Builtin !(forall scope. Index scope)

split :: Index scope -> Split scope
split = \case
  Index index -> Normal index
  Lifted constructor -> Constructor constructor
  Bool -> Builtin Bool
  Char -> Builtin Char
  ST -> Builtin ST
  IO -> Builtin IO
  RealWorld -> Builtin RealWorld
  AnonymousForall -> Builtin AnonymousForall
  AnonymousExists -> Builtin AnonymousExists
  Parameters count -> Builtin (Parameters count)
  Arrow -> Builtin Arrow
  STArrow -> Builtin STArrow
  List -> Builtin List
  NonEmpty -> Builtin NonEmpty
  Tuple count -> Builtin (Tuple count)
  Integer -> Builtin Integer
  Int -> Builtin Int
  Ordering -> Builtin Ordering
  Ratio -> Builtin Ratio
  Float -> Builtin Float
  Double -> Builtin Double
  UnboxedInt -> Builtin UnboxedInt
  UnboxedDouble -> Builtin UnboxedDouble
  Int8 -> Builtin Int8
  Int16 -> Builtin Int16
  Int32 -> Builtin Int32
  Int64 -> Builtin Int64
  Word -> Builtin Word
  Word8 -> Builtin Word8
  Word16 -> Builtin Word16
  Word32 -> Builtin Word32
  Word64 -> Builtin Word64
  Ptr -> Builtin Ptr
  FunPtr -> Builtin FunPtr
  Pointer -> Builtin Pointer
  Num -> Builtin Num
  Enum -> Builtin Enum
  Bounded -> Builtin Bounded
  Eq -> Builtin Eq
  Ord -> Builtin Ord
  Real -> Builtin Real
  Integral -> Builtin Integral
  Ix -> Builtin Ix
  Fractional -> Builtin Fractional
  Floating -> Builtin Floating
  RealFrac -> Builtin RealFrac
  RealFloat -> Builtin RealFloat
  Functor -> Builtin Functor
  Foldable -> Builtin Foldable
  Traversable -> Builtin Traversable
  Applicative -> Builtin Applicative
  Monad -> Builtin Monad
  MonadFail -> Builtin MonadFail
  Semigroup -> Builtin Semigroup
  Monoid -> Builtin Monoid
  Show -> Builtin Show
  Read -> Builtin Read
  Lazy -> Builtin Lazy
  Strict -> Builtin Strict
  Every -> Builtin Every
  Boxed -> Builtin Boxed
  RawInt -> Builtin RawInt
  RawDouble -> Builtin RawDouble
  NoFields -> Builtin NoFields
  Fields -> Builtin Fields
  Kept -> Builtin Kept
  RegionJoin -> Builtin RegionJoin
  RegionMeet -> Builtin RegionMeet
  RegionXor -> Builtin RegionXor
  RegionNot -> Builtin RegionNot
  RegionNone -> Builtin RegionNone
  RegionAll -> Builtin RegionAll
  MultiplicityOne -> Builtin MultiplicityOne
  MultiplicityMany -> Builtin MultiplicityMany
  MultiplicityJoin -> Builtin MultiplicityJoin
  MultiplicityMeet -> Builtin MultiplicityMeet
  MultiplicityXor -> Builtin MultiplicityXor
  MultiplicityNot -> Builtin MultiplicityNot

unlocal :: Index (Local ':+ scope) -> Index scope
unlocal index = case split index of
  Normal normal -> Index $ Type1.unlocal normal
  Constructor lifted -> Lifted $ Constructor.unlocal lifted
  Builtin builtin -> builtin

partialUnshift abort index = case split index of
  Normal index -> Index <$> Type1.partialUnshift abort index
  Constructor index -> Lifted <$> Constructor.partialUnshift abort index
  Builtin index -> pure index
