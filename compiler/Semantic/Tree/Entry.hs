{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- One thing a constructor holds: its type, which may have a @forall@ of its
-- own, whether it is held lazily, strictly, or with a levity that is
-- written for it, and its multiplicity, which is written only on the arrow
-- of a constructor declared with its type: @C :: a %Many -> T@. A field of
-- no multiplicity is linear: the constructor uses it once.
module Semantic.Tree.Entry where

import Semantic.FreeVariables (FreeTypeVariables (..))
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0

import qualified Data.Strict.Maybe as Strict
import Semantic.Tree.Scheme (Scheme)
import Semantic.Tree.Type (Type)
import qualified Semantic.Tree.Type as Type
import qualified Semantic.Tree.Scheme as Scheme
import Semantic.Tree.StrictnessAnnotation (StrictnessAnnotation (..))
import qualified Semantic.Tree.StrictnessAnnotation as StrictnessAnnotation

data Entry position stage scope = Entry
  { startPosition :: !position,
    -- | The scheme of what is held. It may have a @forall@ of its own.
    entry :: !(Scheme position stage scope),
    strict :: !(StrictnessAnnotation position stage scope),
    multiplicity :: !(Strict.Maybe (Type position stage scope))
  }
  deriving (Show, Eq)

instance Shift0.Functor (Entry position stage) where
  map = Shift.mapDefault

instance Shift.Functor (Entry position stage) where
  map category Entry {startPosition, entry, strict, multiplicity} =
    Entry
      { startPosition,
        entry = Shift.map category entry,
        strict = Shift.map category strict,
        multiplicity = fmap (Shift.map category) multiplicity
      }

instance FreeTypeVariables (Entry position) where
  freeTypeVariables target Entry {entry, strict, multiplicity} =
    concat
      [ freeTypeVariables target entry,
        freeTypeVariables target strict,
        foldMap (freeTypeVariables target) multiplicity
      ]

anonymize :: Entry position stage scope -> Entry () stage scope
anonymize Entry {entry, strict, multiplicity} =
  Entry
    { startPosition = (),
      entry = Scheme.anonymize entry,
      strict = StrictnessAnnotation.anonymize strict,
      multiplicity = fmap Type.anonymize multiplicity
    }
