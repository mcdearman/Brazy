{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- A type signature, a type that may have a @forall@ and a context, checked
-- into a tree of its own that is solved afterwards. Its type variables are
-- given kinds yet to be found, and are wobbly where the rest of it is
-- checked.
module Semantic.Check.Temporary.Scheme where

import Control.Monad.ST (ST)
import qualified Core.Tree.Type as Core
import Data.Vector.Strict as Strict (Vector)
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Go.Constraints as Constraints
import qualified Semantic.Check.Go.Type as Type (check)
import Semantic.Check.Temporary.TypePattern (TypePattern (TypePattern), augment)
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
    parameters :: !(Strict.Vector (TypePattern s scope)),
    constraints :: !(Unify.Solve s (Constraints Position Check scope)),
    result :: !(Unify.Solve s (Type Position Check (Local ':+ scope)))
  }

check :: Context s scope -> Semantic.Scheme Position Resolve scope -> ST s (Scheme s scope)
check context Semantic.Scheme {startPosition, implicit, parameters, constraints, result} = do
  let fresh Semantic.TypePattern {position, name} = do
        level <- Unify.fresh Core.universe
        typex <- Unify.fresh (Core.typeWith level)
        pure TypePattern {position, name, typex}
  parameters <- traverse fresh parameters
  constraints <- Constraints.check (augment parameters context) constraints
  result <- Type.check (augment parameters context) Core.typex result
  pure $ Scheme {startPosition, implicit, parameters, constraints, result}

solve :: Context s scope -> Scheme s scope -> Unify.Solve s (Solved.Scheme Position Check scope)
solve context Scheme {startPosition, implicit, parameters = wobbly, constraints, result} = do
  parameters <- traverse (TypePattern.solve context) wobbly
  constraints <- constraints
  result <- result
  pure $ Solved.Scheme {startPosition, implicit, parameters, constraints, result}
