-- |
-- Checking what a written scheme requires: its context, each constraint of
-- which "Semantic.Check.Go.Constraint" checks, or how what it holds is
-- held, lazily, strictly, or at a levity, which is a type of kind
-- @Levity@.
module Semantic.Check.Go.Constraints where

import Control.Monad.ST (ST)
import qualified Core.Tree.Type as Core.Type
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Go.Constraint as Constraint
import qualified Semantic.Check.Go.Type as Type
import Semantic.Scope (Environment (..), Local)
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Constraints (Constraints (..))
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

check ::
  Context s (Local ':+ scope) ->
  Constraints Position Resolve scope ->
  ST s (Unify.Solve s (Constraints Position Check scope))
check context = \case
  Constraints constraints -> do
    constraints <- traverse (Constraint.check context) constraints
    pure $ do
      constraints <- sequence constraints
      pure $ Constraints constraints
  Value {levity} -> do
    levity <- Type.check (Shift0.unshift context) Core.Type.levity levity
    pure $ do
      levity <- levity
      pure Value {levity}
  Lazy -> pure $ pure Lazy
  Strict -> pure $ pure Strict
