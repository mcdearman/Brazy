{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A constraint in Core: a class, and what it is required of, a type
-- variable that the enclosing @forall@ binds applied to some types.
module Core.Tree.Constraint where

import qualified Core.Substitute as Substitute
import Core.Tree.Type (Type, TypeF (Variable), (#))
import qualified Core.Tree.Type as Type
import qualified Core.Type.Substitute as Type.Substitute
import qualified Data.Vector.Strict as Strict
import Data.Void (Void)
import qualified Semantic.Index.Local as Local
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment (..), Local)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import qualified Semantic.Tree.Constraint as Solved

type Constraint = ConstraintF Void

data ConstraintF logical scope = Constraint
  { classx :: !(Type2.Index scope),
    head :: !Int,
    arguments :: !(Strict.Vector (TypeF logical (Local ':+ scope)))
  }
  deriving (Show, Eq)

instance Shift0.Functor (ConstraintF logical) where
  map = Shift.mapDefault

instance Shift.Functor (ConstraintF logical) where
  map category Constraint {classx, head, arguments} =
    Constraint
      { classx = Shift.map category classx,
        head,
        arguments = Shift.map (Shift.Over category) <$> arguments
      }

instance (logical ~ Void) => Substitute.Functor (ConstraintF logical) where
  map = Type.Substitute.mapDefault

instance Type.Substitute.Functor ConstraintF where
  map category Constraint {classx, head, arguments} =
    Constraint
      { classx = Shift.map (Substitute.general $ Type.Substitute.category $ category) classx,
        head,
        arguments = Type.Substitute.map (Type.Substitute.over category) <$> arguments
      }

argument :: Constraint scope -> Type (Local ':+ scope)
argument Constraint {head, arguments} =
  foldl (#) (Variable (Local.Local head)) arguments

-- |
-- A class constraint in Core. An equality is not one: it is kept apart, as
-- it needs no evidence, and is never given here. Nor is a parameter a scheme
-- names, which is kept apart as well (see "Core.Tree.Constraints").
simplify :: Solved.Constraint position Check scope -> Constraint scope
simplify = \case
  Solved.Constraint {classx, head, arguments} ->
    Constraint
      { classx,
        head,
        arguments = Type.simplify <$> arguments
      }
  Solved.Equality {} -> error "an equality where a class constraint was expected"
  Solved.Parameter {} -> error "a parameter where a class constraint was expected"
