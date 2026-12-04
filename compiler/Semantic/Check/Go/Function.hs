-- |
-- Checking one clause of a function: the pattern of each parameter, one at
-- a time, and then the right-hand side, against what the function gives
-- once it has them all.
module Semantic.Check.Go.Function where

import Control.Monad.ST (ST)
import Core.Tree.Type ((-#>))
import qualified Core.Tree.Type as Core
import qualified Core.Tree.Type as Type
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Go.RightHandSide as RightHandSide
import qualified Semantic.Check.Temporary.Pattern as Pattern
import Semantic.Layout (Group)
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.Function as Semantic (Function (..))
import qualified Semantic.Tree.Function as Solved
import qualified Semantic.Unify as Unify
import qualified Core.Type.Substitute as Type.Substitute

check ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.Function Group Resolve scope ->
  ST s (Unify.Solve s (Solved.Function Group Check scope))
check context typex = \case
  Semantic.Plain {rightHandSide} -> do
    rightHandSide <- RightHandSide.check context typex rightHandSide
    pure $ do
      rightHandSide <- rightHandSide
      pure Solved.Plain {rightHandSide}
  Semantic.Bound {functionPosition, patternx, function} -> do
    argument <- Unify.fresh Core.typex
    result <- Unify.fresh Core.typex
    Unify.unify context functionPosition typex (argument -#> result)
    patternx <- Pattern.check context Type.lazy argument patternx
    function <- check (Pattern.augment patternx context) (Type.Substitute.shift result) function
    Pattern.sealed context patternx [argument, result]
    pure $ do
      patternx <- Pattern.solve context patternx
      function <- function
      pure Solved.Bound {functionPosition, patternx, function}
