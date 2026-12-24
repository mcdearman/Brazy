{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What a constructor holds in one of its places, in Core: its type, which
-- may have a @forall@ of its own, and its levity, which says whether it is
-- held strictly.
module Core.Tree.Entry where

import qualified Core.Substitute as Substitute
import Core.Tree.Constraints (ConstraintsF (..))
import Core.Tree.Forall (ForallOver (..))
import qualified Core.Tree.Forall as Forall
import Core.Tree.Type (TypeF)
import qualified Core.Tree.Type as Type
import Data.Void (Void)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import Semantic.Tree.Entry (Restricted (..))
import qualified Semantic.Tree.Entry as Solved
import Semantic.Tree.StrictnessAnnotation (StrictnessAnnotation (..))

type Entry = EntryF Void

data EntryF logical scope = Entry
  { -- | The type of what is held, which may have a @forall@ of its own.
    entry :: !(ForallOver TypeF logical scope),
    levity :: !(TypeF logical scope)
  }
  deriving (Show)

-- |
-- Whether the type of what is held has a @forall@ of its own.
quantified :: EntryF logical scope -> Bool
quantified Entry {entry = ForallOver {parameters, constraints}} = case constraints of
  Value {} -> not (null parameters)
  Constraints {} -> True

instance Shift0.Functor (EntryF logical) where
  map = Shift.mapDefault

instance Shift.Functor (EntryF logical) where
  map category Entry {entry, levity} =
    Entry
      { entry = Shift.map category entry,
        levity = Shift.map category levity
      }

instance (logical ~ Void) => Substitute.Functor (EntryF logical) where
  map category Entry {entry, levity} =
    Entry
      { entry = Substitute.map category entry,
        levity = Substitute.map category levity
      }

simplify :: Solved.Entry position Check scope -> Entry scope
simplify Solved.Entry {entry = Restricted entry, strict} =
  Entry
    { entry = Forall.simplify entry,
      levity = case strict of
        Lazy -> Type.lazy
        Strict -> Type.strict
        Polymorphic {levity} -> Type.simplify levity
    }
