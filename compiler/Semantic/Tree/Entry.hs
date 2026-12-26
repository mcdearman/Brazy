{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- One thing a constructor holds: its type, which may have a @forall@ of its
-- own, and whether it is held lazily, strictly, or with a levity that is
-- written for it.
module Semantic.Tree.Entry where

import Semantic.FreeVariables (FreeTypeVariables (..))
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import qualified Core.Tree.Type as Simple (Type)
import Semantic.Stage (IsResolve)
import Semantic.Tree.Combinators.Inferred (Inferred)
import Semantic.Tree.Scheme (Scheme)
import qualified Semantic.Tree.Scheme as Scheme
import Semantic.Tree.StrictnessAnnotation (StrictnessAnnotation (..))
import qualified Semantic.Tree.StrictnessAnnotation as StrictnessAnnotation

data Entry position stage scope = Entry
  { startPosition :: !position,
    -- | The scheme of what is held. It may have a @forall@ of its own.
    entry :: !(Scheme position stage scope),
    strict :: !(StrictnessAnnotation position stage scope),
    -- | How it is kept, once checked: a representation with no variable in
    -- it, as the type that says it.
    representation :: !(Inferred Simple.Type stage scope)
  }
  deriving (Show)

-- How it is kept goes by its type.
instance (Eq position, IsResolve stage) => Eq (Entry position stage scope) where
  Entry {startPosition, entry, strict} == Entry {startPosition = startPosition', entry = entry', strict = strict'} =
    startPosition == startPosition' && entry == entry' && strict == strict'

instance Shift0.Functor (Entry position stage) where
  map = Shift.mapDefault

instance Shift.Functor (Entry position stage) where
  map category Entry {startPosition, entry, strict, representation} =
    Entry
      { startPosition,
        entry = Shift.map category entry,
        strict = Shift.map category strict,
        representation = Shift.map category representation
      }

instance FreeTypeVariables (Entry position) where
  freeTypeVariables target Entry {entry, strict} =
    concat
      [ freeTypeVariables target entry,
        freeTypeVariables target strict
      ]

anonymize :: Entry position stage scope -> Entry () stage scope
anonymize Entry {entry, strict, representation} =
  Entry
    { startPosition = (),
      entry = Scheme.anonymize entry,
      strict = StrictnessAnnotation.anonymize strict,
      representation
    }
