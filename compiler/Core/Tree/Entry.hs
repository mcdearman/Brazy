{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What a constructor holds in one of its places, in Core: a scheme. It may
-- have a @forall@ of its own. Its constraints slot says how it is held: a
-- value has a levity there, which says whether it is held strictly, and a
-- name has the constraints it requires, and is held as a function of the
-- evidence for them, which is always a value. Beside it is its
-- multiplicity: @One@ for what the constructor is linear in, which is what
-- a field is unless its declaration says otherwise.
module Core.Tree.Entry where

import Core.Representation (Representation)
import qualified Core.Representation as Representation (known)
import qualified Core.Substitute as Substitute
import Core.Tree.Constraints (ConstraintsF (..))
import Core.Tree.Forall (ForallOver (..))
import qualified Core.Tree.Forall as Forall
import Core.Tree.Type (TypeF)
import qualified Core.Tree.Type as Type
import qualified Data.Strict.Maybe as Strict
import Data.Void (Void)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import qualified Semantic.Tree.Entry as Solved
import Semantic.Tree.StrictnessAnnotation (StrictnessAnnotation (..))

type Entry = EntryF Void

data EntryF logical scope = Entry
  { -- | The scheme of what is held.
    entry :: !(ForallOver TypeF logical scope),
    multiplicity :: TypeF logical scope,
    -- | How it is kept.
    representation :: !Representation
  }
  deriving (Show)

-- |
-- How what is held is held: a value by its levity, and a name, which is a
-- function of its evidence, strictly.
levity :: EntryF logical scope -> TypeF logical scope
levity Entry {entry = ForallOver {constraints}} = case constraints of
  Value {levity} -> levity
  Constraints {} -> Type.strict

-- |
-- Whether the type of what is held has a @forall@ of its own.
quantified :: EntryF logical scope -> Bool
quantified Entry {entry = ForallOver {parameters, constraints}} = case constraints of
  Value {} -> not (null parameters)
  Constraints {} -> True

instance Shift0.Functor (EntryF logical) where
  map = Shift.mapDefault

instance Shift.Functor (EntryF logical) where
  map category Entry {entry, multiplicity, representation} =
    Entry
      { entry = Shift.map category entry,
        multiplicity = Shift.map category multiplicity,
        representation
      }

instance (logical ~ Void) => Substitute.Functor (EntryF logical) where
  map category Entry {entry, multiplicity, representation} =
    Entry
      { entry = Substitute.map category entry,
        multiplicity = Substitute.map category multiplicity,
        representation
      }

simplify :: Solved.Entry position Check scope -> Entry scope
simplify Solved.Entry {entry, strict, multiplicity, representation = Solved representation} =
  Entry
    { entry = case Forall.simplify entry of
        -- A value is held as its annotation says.
        scheme@ForallOver {constraints = Value {}} -> scheme {constraints = Value {levity}}
        -- A name is a function of its evidence, which is a value whatever
        -- is written, as in GHC.
        scheme -> scheme,
      multiplicity = case multiplicity of
        Strict.Nothing -> Type.one
        Strict.Just multiplicity -> Type.simplify multiplicity,
      representation = case Representation.known representation of
        Just representation -> representation
        Nothing -> error "a field that is kept in a way that varies"
    }
  where
    levity = case strict of
      Lazy -> Type.lazy
      Strict -> Type.strict
      Polymorphic {levity} -> Type.simplify levity
