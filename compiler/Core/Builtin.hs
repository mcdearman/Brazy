-- |
-- Where Core finds the definitions of the builtin types and classes. For a
-- 'Type2.Index', 'index' gives the data type, class or class defaults that
-- the @Builtin.*@ modules define for a builtin, and passes an ordinary index
-- on to the lookup it is given; 'kind' gives the kind of any of them.
module Core.Builtin where

import {-# SOURCE #-} qualified Builtin.Applicative as Applicative
import {-# SOURCE #-} qualified Builtin.Bool as Bool
import {-# SOURCE #-} qualified Builtin.Bounded as Bounded
import {-# SOURCE #-} qualified Builtin.Enum as Enum
import {-# SOURCE #-} qualified Builtin.Eq as Eq
import {-# SOURCE #-} qualified Builtin.Floating as Floating
import {-# SOURCE #-} qualified Builtin.Foldable as Foldable
import {-# SOURCE #-} qualified Builtin.Fractional as Fractional
import {-# SOURCE #-} qualified Builtin.Functor as Functor
import {-# SOURCE #-} qualified Builtin.Integral as Integral
import {-# SOURCE #-} qualified Builtin.Ix as Ix
import {-# SOURCE #-} qualified Builtin.List as List
import {-# SOURCE #-} qualified Builtin.Monad as Monad
import {-# SOURCE #-} qualified Builtin.MonadFail as MonadFail
import {-# SOURCE #-} qualified Builtin.Monoid as Monoid
import {-# SOURCE #-} qualified Builtin.NonEmpty as NonEmpty
import {-# SOURCE #-} qualified Builtin.Num as Num
import {-# SOURCE #-} qualified Builtin.Ord as Ord
import {-# SOURCE #-} qualified Builtin.Ordering as Ordering
import {-# SOURCE #-} qualified Builtin.IO as IO
import {-# SOURCE #-} qualified Builtin.Pointer as Pointer
import {-# SOURCE #-} qualified Builtin.Ptr as Ptr
import {-# SOURCE #-} qualified Builtin.FunPtr as FunPtr
import {-# SOURCE #-} qualified Builtin.Int8 as Int8
import {-# SOURCE #-} qualified Builtin.Int16 as Int16
import {-# SOURCE #-} qualified Builtin.Int32 as Int32
import {-# SOURCE #-} qualified Builtin.Int64 as Int64
import {-# SOURCE #-} qualified Builtin.Word as Word
import {-# SOURCE #-} qualified Builtin.Word8 as Word8
import {-# SOURCE #-} qualified Builtin.Word16 as Word16
import {-# SOURCE #-} qualified Builtin.Word32 as Word32
import {-# SOURCE #-} qualified Builtin.Word64 as Word64
import {-# SOURCE #-} qualified Builtin.Ratio as Ratio
import {-# SOURCE #-} qualified Builtin.Real as Real
import {-# SOURCE #-} qualified Builtin.RealFloat as RealFloat
import {-# SOURCE #-} qualified Builtin.RealFrac as RealFrac
import {-# SOURCE #-} qualified Builtin.Semigroup as Semigroup
import {-# SOURCE #-} qualified Builtin.Show as Show
import {-# SOURCE #-} qualified Builtin.Traversable as Traversable
import qualified Builtin.Tuple as Tuple
import Core.Tree.Class (Class)
import qualified Core.Tree.Class as Class
import Core.Tree.ClassExtra (ClassExtra (..))
import Core.Tree.Data (Data)
import qualified Core.Tree.Data as Data
import Core.Tree.Type (Type, (-#>))
import qualified Core.Tree.Type as Type (TypeF (..), constructor, region, represented, typex)
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Type as Type (Index)
import qualified Semantic.Index.Type2 as Type2
import {-# SOURCE #-} qualified Builtin.Read as Read

kind ::
  (Type scope -> typex) ->
  (Type.Index scope -> typex) ->
  (Constructor.Index scope -> typex) ->
  Type2.Index scope ->
  typex
kind pure typex constructor = \case
  Type2.Index normal -> typex normal
  Type2.Lifted normal -> constructor normal
  real -> pure $ case real of
    Type2.Bool -> dataKind
    Type2.NonEmpty -> dataKind
    Type2.List -> dataKind
    Type2.Tuple {} -> dataKind
    Type2.Ordering -> dataKind
    Type2.Ratio -> dataKind
    Type2.IO -> dataKind
    Type2.Ptr -> dataKind
    Type2.Pointer -> dataKind
    Type2.FunPtr -> dataKind
    Type2.Int8 -> dataKind
    Type2.Int16 -> dataKind
    Type2.Int32 -> dataKind
    Type2.Int64 -> dataKind
    Type2.Word -> dataKind
    Type2.Word8 -> dataKind
    Type2.Word16 -> dataKind
    Type2.Word32 -> dataKind
    Type2.Word64 -> dataKind
    Type2.RealWorld -> Type.region
    Type2.AnonymousForall -> Type.typex -#> Type.typex
    Type2.AnonymousExists -> Type.typex -#> Type.typex
    Type2.Char -> Type.typex
    Type2.ST -> Type.region -#> Type.typex -#> Type.typex
    Type2.Arrow -> Type.typex -#> Type.typex -#> Type.typex
    Type2.Integer -> Type.typex
    Type2.Int -> Type.typex
    Type2.Float -> Type.typex
    Type2.Double -> Type.typex
    Type2.UnboxedInt -> Type.represented (Type.constructor Type2.RawInt)
    Type2.UnboxedDouble -> Type.represented (Type.constructor Type2.RawDouble)
    Type2.Num -> classKind
    Type2.Enum -> classKind
    Type2.Bounded -> classKind
    Type2.Eq -> classKind
    Type2.Ord -> classKind
    Type2.Real -> classKind
    Type2.Integral -> classKind
    Type2.Ix -> classKind
    Type2.Fractional -> classKind
    Type2.Floating -> classKind
    Type2.RealFrac -> classKind
    Type2.RealFloat -> classKind
    Type2.Functor -> classKind
    Type2.Foldable -> classKind
    Type2.Traversable -> classKind
    Type2.Applicative -> classKind
    Type2.Monad -> classKind
    Type2.MonadFail -> classKind
    Type2.Semigroup -> classKind
    Type2.Monoid -> classKind
    Type2.Show -> classKind
    Type2.Read -> classKind
    Type2.Lazy -> Type.Levity
    Type2.Strict -> Type.Levity
    Type2.Every -> Type.typex
    Type2.Boxed -> Type.Representation
    Type2.RawInt -> Type.Representation
    Type2.RawDouble -> Type.Representation
    Type2.NoFields -> Type.Representation
    Type2.Fields -> Type.Representation -#> Type.Representation -#> Type.Representation
    Type2.Kept -> Type.Representation -#> Type.Levity
    -- A region is of a kind of its own, Region, which no value's type is
    -- of: the state of an action is one, and so is what the operators of
    -- regions make.
    Type2.RegionJoin -> Type.region -#> Type.region -#> Type.region
    Type2.RegionMeet -> Type.region -#> Type.region -#> Type.region
    Type2.RegionXor -> Type.region -#> Type.region -#> Type.region
    Type2.RegionNot -> Type.region -#> Type.region
    -- @a -[s]> b@ is the arrow given its parameter, its region and its
    -- result, in that order.
    Type2.STArrow -> Type.typex -#> Type.region -#> Type.typex -#> Type.typex
    Type2.RegionNone -> Type.region
    Type2.RegionAll -> Type.region
    Type2.MultiplicityOne -> Type.Multiplicity
    Type2.MultiplicityMany -> Type.Multiplicity
    Type2.MultiplicityJoin -> Type.Multiplicity -#> Type.Multiplicity -#> Type.Multiplicity
    Type2.MultiplicityMeet -> Type.Multiplicity -#> Type.Multiplicity -#> Type.Multiplicity
    Type2.MultiplicityXor -> Type.Multiplicity -#> Type.Multiplicity -#> Type.Multiplicity
    Type2.MultiplicityNot -> Type.Multiplicity -#> Type.Multiplicity
    where
      dataKind = Data.kind $ index id (error "bad index") real
      classKind = Class.kind $ index id (error "bad index") real

class Builtin builtin where
  index ::
    (builtin scope -> target) ->
    (Type.Index scope -> target) ->
    Type2.Index scope ->
    target

instance Builtin Data where
  index pure normal = \case
    Type2.Index index -> normal index
    Type2.Bool -> pure Bool.definition
    Type2.List -> pure List.definition
    Type2.NonEmpty -> pure NonEmpty.definition
    Type2.Tuple n -> pure (Tuple.definition n)
    Type2.Ordering -> pure Ordering.definition
    Type2.Ratio -> pure Ratio.definition
    Type2.IO -> pure IO.definition
    Type2.Ptr -> pure Ptr.definition
    Type2.Pointer -> pure Pointer.definition
    Type2.FunPtr -> pure FunPtr.definition
    Type2.Int8 -> pure Int8.definition
    Type2.Int16 -> pure Int16.definition
    Type2.Int32 -> pure Int32.definition
    Type2.Int64 -> pure Int64.definition
    Type2.Word -> pure Word.definition
    Type2.Word8 -> pure Word8.definition
    Type2.Word16 -> pure Word16.definition
    Type2.Word32 -> pure Word32.definition
    Type2.Word64 -> pure Word64.definition
    _ -> error "bad data index"

instance Builtin Class where
  index pure normal = \case
    Type2.Index index -> normal index
    Type2.Num -> pure Num.definition
    Type2.Enum -> pure Enum.definition
    Type2.Bounded -> pure Bounded.definition
    Type2.Eq -> pure Eq.definition
    Type2.Ord -> pure Ord.definition
    Type2.Real -> pure Real.definition
    Type2.Integral -> pure Integral.definition
    Type2.Ix -> pure Ix.definition
    Type2.Fractional -> pure Fractional.definition
    Type2.Floating -> pure Floating.definition
    Type2.RealFrac -> pure RealFrac.definition
    Type2.RealFloat -> pure RealFloat.definition
    Type2.Functor -> pure Functor.definition
    Type2.Foldable -> pure Foldable.definition
    Type2.Traversable -> pure Traversable.definition
    Type2.Applicative -> pure Applicative.definition
    Type2.Monad -> pure Monad.definition
    Type2.MonadFail -> pure MonadFail.definition
    Type2.Semigroup -> pure Semigroup.definition
    Type2.Monoid -> pure Monoid.definition
    Type2.Show -> pure Show.definition
    Type2.Read -> pure Read.definition
    _ -> error "bad class index"

instance Builtin ClassExtra where
  index pure normal = \case
    Type2.Index index -> normal index
    Type2.Num -> pure Num.extra
    Type2.Enum -> pure Enum.extra
    Type2.Bounded -> pure Bounded.extra
    Type2.Eq -> pure Eq.extra
    Type2.Ord -> pure Ord.extra
    Type2.Real -> pure Real.extra
    Type2.Integral -> pure Integral.extra
    Type2.Ix -> pure Ix.extra
    Type2.Fractional -> pure Fractional.extra
    Type2.Floating -> pure Floating.extra
    Type2.RealFrac -> pure RealFrac.extra
    Type2.RealFloat -> pure RealFloat.extra
    Type2.Functor -> pure Functor.extra
    Type2.Foldable -> pure Foldable.extra
    Type2.Traversable -> pure Traversable.extra
    Type2.Applicative -> pure Applicative.extra
    Type2.Monad -> pure Monad.extra
    Type2.MonadFail -> pure MonadFail.extra
    Type2.Semigroup -> pure Semigroup.extra
    Type2.Monoid -> pure Monoid.extra
    Type2.Show -> pure Show.extra
    Type2.Read -> pure Read.extra
    _ -> error "bad class index"
