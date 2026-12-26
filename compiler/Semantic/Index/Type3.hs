-- |
-- What a type constructor name can be resolved to: an
-- "Semantic.Index.Type2" index, or one of the builtin names for kinds and
-- universes (@Type@, @TYPE@, @Representation@, @Constraint@, @Small@, @Large@, @Universe@,
-- @Levity@, @Multiplicity@, @Region@).
module Semantic.Index.Type3 where

import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Prelude hiding (map, traverse)

data Index scope
  = Index !(Type2.Index scope)
  | Type
  | Constraint
  | -- | @TYPE@, given a representation: the kind of the types whose values
    -- are kept that way.
    Represented
  | Representation
  | Small
  | Large
  | Universe
  | Levity
  | Multiplicity
  | Region
  deriving (Show, Eq, Ord)

instance Shift0.Functor Index where
  map = Shift.mapDefault

instance Shift.Functor Index where
  map category = \case
    Index index -> Index $ Shift.map category index
    Type -> Type
    Constraint -> Constraint
    Represented -> Represented
    Representation -> Representation
    Small -> Small
    Large -> Large
    Universe -> Universe
    Levity -> Levity
    Multiplicity -> Multiplicity
    Region -> Region

toType2 :: Type2.Index scope -> Index scope -> Type2.Index scope
toType2 _ (Index index) = index
toType2 index _ = index
