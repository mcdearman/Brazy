{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What a @forall@ or type lambda of Core requires: its constraints, which
-- evidence is passed for, and the parameters it names, which are given with
-- the evidence; or, when it has neither, the levity of the value. Also what
-- an instance requires.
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
import {-# SOURCE #-} Core.Tree.Forall (ForallOver)
import {-# SOURCE #-} qualified Core.Tree.Forall as Forall
import Syntax.Variable (VariableIdentifier)

type Constraints = ConstraintsF Void

-- |
-- A scheme that requires something, or names parameters, is a function of
-- the evidence and the parameters, which takes them all at once, the
-- evidence first, in one call (see "Semantic.Check.Parameters"). The
-- parameters are kept apart from the classes, as the equations of a
-- context are (see 'Core.Tree.Forall.ForallOver'): the evidence for the
-- classes is solved, and found by its place among them, and the parameters
-- are given by the use, by position.
data ConstraintsF logical scope
  = Constraints !(Strict.Vector (ConstraintF logical scope)) !(Strict.Vector (ParameterF logical (Local ':+ scope)))
  | Value
      { levity :: !(TypeF logical scope)
      }
  deriving (Show)

instance (Eq logical) => Eq (ConstraintsF logical scope) where
  Constraints required parameters == Constraints required' parameters' =
    required == required' && parameters == parameters'
  Value {levity} == Value {levity = levity'} = levity == levity'
  _ == _ = False

type Parameter = ParameterF Void

-- |
-- A parameter a scheme names, as in @forall a. (Num a, x :: a). a@: its
-- name, which is only for showing it, and its own scheme, in terms of the
-- variables of the scheme it is a parameter of.
data ParameterF logical scope = Parameter
  { name :: !VariableIdentifier,
    scheme :: !(ForallOver TypeF logical scope)
  }
  deriving (Show)

-- |
-- Two parameters are the same if their schemes are: their names do not
-- matter.
instance (Eq logical) => Eq (ParameterF logical scope) where
  Parameter {scheme} == Parameter {scheme = scheme'} = Forall.equal scheme scheme'

instance Shift0.Functor (ParameterF logical) where
  map = Shift.mapDefault

instance Shift.Functor (ParameterF logical) where
  map category Parameter {name, scheme} = Parameter {name, scheme = Shift.map category scheme}

instance Type.Substitute.Functor ParameterF where
  map category Parameter {name, scheme} = Parameter {name, scheme = Type.Substitute.map category scheme}

-- |
-- The type variables, and what is not worked out yet, in a parameter.
parameterLogicals :: ParameterF logical scope -> [logical]
parameterLogicals Parameter {scheme} = Forall.logicals scheme

instance (Show logical) => Scope.Show (ConstraintsF logical) where
  showsPrec = showsPrec

instance Shift0.Functor (ConstraintsF logical) where
  map = Shift.mapDefault

instance Shift.Functor (ConstraintsF logical) where
  map category = \case
    Constraints constraints parameters ->
      Constraints (Shift.map category <$> constraints) (Shift.map (Shift.Over category) <$> parameters)
    Value {levity} ->
      Value
        { levity = Shift.map category levity
        }

instance (logical ~ Void) => Substitute.Functor (ConstraintsF logical) where
  map = Type.Substitute.mapDefault

instance Type.Substitute.Functor ConstraintsF where
  map category = \case
    Constraints constraints parameters ->
      Constraints (Type.Substitute.map category <$> constraints) (Type.Substitute.map (Type.Substitute.over category) <$> parameters)
    Value {levity} ->
      Value
        { levity = Type.Substitute.map category levity
        }

-- |
-- What a context requires with evidence, and the parameters it names. The
-- equalities in it are left out, see 'equalities'; a context of equalities
-- alone is that of a lazy value, as no evidence is passed for them. An
-- empty context, @() =>@, is still a function of no evidence, worked out
-- at each use.
simplify :: Semantic.Constraints position Check scope -> Constraints scope
simplify = \case
  Semantic.Constraints constraints
    | not (null constraints),
      null classes,
      null parameters ->
        Value {levity = Type.lazy}
    | otherwise -> Constraints (Strict.Vector.fromList classes) (Strict.Vector.fromList parameters)
    where
      classes = [Constraint.simplify constraint | constraint@Solved.Constraint {} <- toList constraints]
      parameters = [Parameter {name, scheme = Forall.simplify scheme} | Solved.Parameter {name, scheme} <- toList constraints]
  Semantic.Value {levity} ->
    Value
      { levity = Type.simplify levity
      }
  Semantic.Lazy -> Value {levity = Type.lazy}
  Semantic.Strict -> Value {levity = Type.strict}

-- |
-- The parameters a context names, if it is a function of them.
parameters :: ConstraintsF logical scope -> [ParameterF logical (Local ':+ scope)]
parameters = \case
  Constraints _ parameters -> toList parameters
  Value {} -> []

-- |
-- The equalities of a context, @t ~ u@, which need no evidence.
equalities :: Semantic.Constraints position Check scope -> [(Type (Local ':+ scope), Type (Local ':+ scope))]
equalities = \case
  Semantic.Constraints constraints ->
    [(Type.simplify left, Type.simplify right) | Solved.Equality {left, right} <- toList constraints]
  _ -> []
