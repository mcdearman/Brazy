-- |
-- Checking one alternative of a @case@ or a lambda case: its pattern,
-- against the type of what is taken apart, and its right-hand side, against
-- the type the whole gives, with what the pattern binds in scope. What the
-- pattern names is bound at the multiplicity given, which is what is
-- taken apart is used at (see "Semantic.Check.Linear").
module Semantic.Check.Go.Alternative where

import Control.Monad.ST (ST)
import qualified Core.Tree.Type as Core.Type
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Go.RightHandSide as RightHandSide
import qualified Semantic.Check.Linear as Linear
import qualified Semantic.Check.Temporary.Pattern as Pattern
import Semantic.Layout (Group)
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.Alternative as Semantic
import qualified Semantic.Tree.Alternative as Solved
import qualified Semantic.Unify as Unify
import qualified Core.Type.Substitute as Type.Substitute

check ::
  Context s scope ->
  Unify.Type s scope ->
  Unify.Type s scope ->
  Unify.Type s scope ->
  Semantic.Alternative Group Resolve scope ->
  ST s (Unify.Solve s (Solved.Alternative Group Check scope))
check context multiplicity typex binder Semantic.Alternative {parameter, rightHandSide} = do
  parameter <- Pattern.check context Core.Type.lazy binder parameter
  parameter <- Linear.bind context multiplicity parameter
  rightHandSide <- RightHandSide.check (Pattern.augment parameter context) (Type.Substitute.shift typex) rightHandSide
  Linear.close context parameter
  Pattern.sealed context parameter [binder, typex]
  pure $ do
    parameter <- Pattern.solve context parameter
    rightHandSide <- rightHandSide
    pure Solved.Alternative {parameter, rightHandSide}
