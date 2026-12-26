{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What is known of a field selector where it is used, once checking is
-- done, for Core: that it is of a newtype; or the levity of the field, when
-- it is in the same place in every constructor; or else, for each
-- constructor, how many things it holds and where the field is in it, if it
-- has it. While checking, it is the one in
-- "Semantic.Check.Temporary.SelectorInfo".
module Semantic.Tree.Info.Selector where

import Core.Representation (Representation (Boxed))
import qualified Core.Tree.Instanciation as Simple (Instanciation)
import qualified Core.Tree.Type as Simple (Type)
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0

data SelectorInfo scope
  = Newtype
  | Uniform
      { levity :: !(Simple.Type scope),
        -- | How what it is a field of is kept: an unboxed struct is not boxed.
        whole :: !Representation
      }
  | Disjoint
      { select :: !(Strict.Vector (Select scope))
      }
  | -- | A field in the same place in every constructor whose scheme
    -- requires something: it is taken at the types and with the evidence
    -- given here.
    Constrained
      { instanciation :: !(Simple.Instanciation scope)
      }
  | -- | A field in different places in different constructors whose
    -- scheme requires something: selected as 'Disjoint' selects, and
    -- taken as 'Constrained' takes it.
    ConstrainedDisjoint
      { select :: !(Strict.Vector (Select scope)),
        instanciation :: !(Simple.Instanciation scope)
      }
  | -- | The field of a newtype whose scheme requires something, taken in
    -- the same way.
    ConstrainedNewtype
      { instanciation :: !(Simple.Instanciation scope)
      }
  deriving (Show)

instance Scope.Show SelectorInfo where
  showsPrec = showsPrec

-- |
-- How what a field is selected from is kept.
from :: SelectorInfo scope -> Representation
from = \case
  Uniform {whole} -> whole
  _ -> Boxed

data Select scope
  = Select
      { entryCount :: !Int,
        specificLevity :: !(Simple.Type scope),
        selection :: !Int
      }
  | Bottom
      { entryCount :: !Int
      }
  deriving (Show)

instance Shift0.Functor SelectorInfo where
  map = Shift.mapDefault

instance Shift.Functor SelectorInfo where
  map category = \case
    Newtype -> Newtype
    Uniform {levity, whole} -> Uniform {levity = Shift.map category levity, whole}
    Disjoint {select} -> Disjoint {select = Shift.map category <$> select}
    Constrained {instanciation} -> Constrained {instanciation = Shift.map category instanciation}
    ConstrainedDisjoint {select, instanciation} ->
      ConstrainedDisjoint {select = Shift.map category <$> select, instanciation = Shift.map category instanciation}
    ConstrainedNewtype {instanciation} -> ConstrainedNewtype {instanciation = Shift.map category instanciation}

instance Shift0.Functor Select where
  map = Shift.mapDefault

instance Shift.Functor Select where
  map category = \case
    Select {entryCount, specificLevity, selection} ->
      Select
        { entryCount,
          specificLevity = Shift.map category specificLevity,
          selection
        }
    Bottom {entryCount} -> Bottom {entryCount}
