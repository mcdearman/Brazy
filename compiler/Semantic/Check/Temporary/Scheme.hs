{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- A type signature, a type that may have a @forall@ and a context, checked
-- into a tree of its own that is solved afterwards. Its type variables are
-- given kinds yet to be found, and are wobbly where the rest of it is
-- checked.
module Semantic.Check.Temporary.Scheme where

import Control.Monad.ST (ST)
import qualified Core.Tree.Type as Core
import qualified Core.Type.Substitute as Type.Substitute (logical)
import Data.Traversable (for)
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Vector.Strict as Strict.Vector (zipWith)
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Go.Constraints as Constraints
import qualified Semantic.Check.Go.Type as Type (check)
import Semantic.Check.Temporary.TypePattern (TypePattern (..), augmentWith)
import qualified Semantic.Check.Temporary.TypePattern as TypePattern
import Semantic.Scope (Environment (..), Local)
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Constraints (Constraints)
import qualified Semantic.Tree.Scheme as Semantic (Scheme (..))
import qualified Semantic.Tree.Scheme as Solved (Scheme (..))
import Semantic.Tree.Type (Type)
import qualified Semantic.Tree.TypePattern as Semantic (TypePattern (..))
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

data Scheme s scope = Scheme
  { startPosition :: !Position,
    implicit :: !Bool,
    parameters :: !(Strict.Vector (TypePattern s (Local ':+ scope))),
    constraints :: !(Unify.Solve s (Constraints Position Check scope)),
    -- | How values of the type are kept.
    representation :: !(Unify.Type s (Local ':+ scope)),
    result :: !(Unify.Solve s (Type Position Check (Local ':+ scope)))
  }

check :: Context s scope -> Semantic.Scheme Position Resolve scope -> ST s (Scheme s scope)
check context Semantic.Scheme {startPosition, implicit, parameters, constraints, result} = do
  parameters <- kinded context parameters
  constraints <- Constraints.check (within parameters context) constraints
  representation <- Unify.fresh Core.representation
  result <- Type.check (within parameters context) (Core.represented representation) result
  pure $ Scheme {startPosition, implicit, parameters, constraints, representation, result}

-- |
-- The variables a @forall@ binds. All of them are there for the kinds that
-- are written for them.
kinded ::
  Context s scope ->
  Strict.Vector (Semantic.TypePattern Position Resolve (Local ':+ scope)) ->
  ST s (Strict.Vector (TypePattern s (Local ':+ scope)))
kinded context parameters = do
  let fresh Semantic.TypePattern {name} = do
        level <- Unify.fresh Core.universe
        typex <- Unify.fresh (Core.typeWith level)
        pure (name, typex)
  named <- traverse fresh parameters
  let inner = augmentWith named context
      written (name, typex) Semantic.TypePattern {position, kind} = do
        kind <- for kind $ \kind -> do
          kind <- Type.check inner Core.kind kind
          kind <- Unify.runSolve kind
          Unify.unify inner position typex (Type.Substitute.logical (Core.simplify kind))
          pure (pure kind)
        pure TypePattern {position, name, kind, typex}
  sequence $ Strict.Vector.zipWith written named parameters

within :: Strict.Vector (TypePattern s (Local ':+ scope)) -> Context s scope -> Context s (Local ':+ scope)
within parameters = augmentWith ((\TypePattern {name, typex} -> (name, typex)) <$> parameters)

-- |
-- Say that values of a type with a @forall@ of its own are boxed, as they
-- are wherever something that is not yet given its types is held or given: as
-- a method, a field, or a parameter.
boxed :: Context s scope -> Scheme s scope -> ST s ()
boxed context Scheme {startPosition, parameters, representation} =
  Unify.unify (within parameters context) startPosition Core.typex (Core.represented representation)

solve :: Context s scope -> Scheme s scope -> Unify.Solve s (Solved.Scheme Position Check scope)
solve context Scheme {startPosition, implicit, parameters = wobbly, constraints, result} = do
  parameters <- traverse (TypePattern.solve (within wobbly context)) wobbly
  constraints <- constraints
  result <- result
  pure $ Solved.Scheme {startPosition, implicit, parameters, constraints, result}
