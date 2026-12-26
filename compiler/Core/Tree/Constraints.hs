{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What a @forall@ or type lambda of Core requires: its constraints, which
-- evidence is passed for, or, when it has none, the levity of the value.
-- Also what an instance requires.
module Core.Tree.Constraints where

import qualified Core.Substitute as Substitute
import Core.Tree.Constraint (ConstraintF)
import qualified Core.Tree.Constraint as Constraint
import Core.Tree.Type (TypeF)
import qualified Core.Tree.Type as Type
import qualified Core.Type.Substitute as Type.Substitute
import qualified Data.Vector.Strict as Strict
import Data.Void (Void)
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import qualified Semantic.Tree.Constraint as Solved
import qualified Semantic.Tree.Constraints as Semantic
import Semantic.Scope (Environment ((:+)), Local)
import Core.Tree.Type (Type)
import Data.Foldable (toList)
import qualified Data.Vector.Strict as Strict.Vector

type Constraints = ConstraintsF Void

data ConstraintsF logical scope
  = Constraints !(Strict.Vector (ConstraintF logical scope))
  | Value
      { levity :: !(TypeF logical scope)
      }
  deriving (Show, Eq)

instance (Show logical) => Scope.Show (ConstraintsF logical) where
  showsPrec = showsPrec

instance Shift0.Functor (ConstraintsF logical) where
  map = Shift.mapDefault

instance Shift.Functor (ConstraintsF logical) where
  map category = \case
    Constraints constraints -> Constraints $ Shift.map category <$> constraints
    Value {levity} ->
      Value
        { levity = Shift.map category levity
        }

instance (logical ~ Void) => Substitute.Functor (ConstraintsF logical) where
  map = Type.Substitute.mapDefault

instance Type.Substitute.Functor ConstraintsF where
  map category = \case
    Constraints constraints -> Constraints $ Type.Substitute.map category <$> constraints
    Value {levity} ->
      Value
        { levity = Type.Substitute.map category levity
        }

-- |
-- What a context requires with evidence. The equalities in it are left out,
-- see 'equalities'; a context of equalities alone is that of a lazy value,
-- as no evidence is passed for them. An empty context, @() =>@, is still a
-- function of no evidence, worked out at each use.
simplify :: Semantic.Constraints position Check scope -> Constraints scope
simplify = \case
  Semantic.Constraints constraints
    | not (null constraints),
      null classes ->
        Value {levity = Type.lazy}
    | otherwise -> Constraints (Strict.Vector.fromList classes)
    where
      classes = [Constraint.simplify constraint | constraint@Solved.Constraint {} <- toList constraints]
  Semantic.Value {levity} ->
    Value
      { levity = Type.simplify levity
      }
  Semantic.Lazy -> Value {levity = Type.lazy}
  Semantic.Strict -> Value {levity = Type.strict}

-- |
-- The equalities of a context, @t ~ u@, which need no evidence.
equalities :: Semantic.Constraints position Check scope -> [(Type (Local ':+ scope), Type (Local ':+ scope))]
equalities = \case
  Semantic.Constraints constraints ->
    [(Type.simplify left, Type.simplify right) | Solved.Equality {left, right} <- toList constraints]
  _ -> []
