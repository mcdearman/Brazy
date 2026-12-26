-- |
-- Checking what comes after a lambda's first parameter: its other
-- parameters, one at a time, and what it gives once it has them all. The
-- first parameter is checked in "Semantic.Check.Go.Expression".
module Semantic.Check.Go.Lambda where

import Control.Monad.ST (ST)
import qualified Semantic.Check.Arrow as Arrow
import Semantic.Check.Context (Context)
import {-# SOURCE #-} qualified Semantic.Check.Go.Expression as Expression
import qualified Semantic.Check.Linear as Linear
import qualified Semantic.Check.Temporary.Pattern as Pattern
import Semantic.Layout (Group)
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import qualified Semantic.Tree.Lambda as Semantic
import qualified Semantic.Tree.Lambda as Solved
import qualified Semantic.Unify as Unify
import qualified Core.Type.Substitute as Type.Substitute

check ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.Lambda Group Resolve scope ->
  ST s (Unify.Solve s (Solved.Lambda Group Check scope))
check context typex = \case
  Semantic.Plain {plain} -> do
    plain <- Expression.check context typex plain
    pure $ do
      plain <- plain
      pure Solved.Plain {plain}
  Semantic.Bound {boundPosition, parameter, body} -> do
    -- What the function is to be is said before its parameter is looked
    -- at, as for the first parameter of a lambda.
    (parameter, levity, resultType) <- Arrow.bound context boundPosition typex parameter
    body <- check (Pattern.augment parameter context) (Type.Substitute.shift resultType) body
    Linear.close context parameter
    Pattern.sealed context parameter [typex]
    pure $ do
      parameter <- Pattern.solve context parameter
      levity <- Unify.solve context boundPosition levity
      body <- body
      pure Solved.Bound {boundPosition, levity = Solved levity, parameter, body}
