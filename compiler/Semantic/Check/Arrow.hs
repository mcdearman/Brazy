-- |
-- Taking apart the type that a function is checked against: a function
-- that is given its argument evaluated, @!a -> b@, or else a plain one.
module Semantic.Check.Arrow where

import Control.Monad.ST (ST)
import Core.Tree.Type ((-#>))
import qualified Core.Tree.Type as Core
import Semantic.Check.Context (Context)
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

-- |
-- The levity a function's parameter is bound at, its parameter and what it
-- gives. A function whose type is known to be @!a -> b@ binds its parameter
-- strictly: what calls it evaluates the argument first. A type that is not
-- known to be that is made a plain function.
parameter ::
  Context s scope ->
  Position ->
  Unify.Type s scope ->
  ST s (Unify.Type s scope, Unify.Type s scope, Unify.Type s scope)
parameter context position typex =
  Unify.function typex >>= \case
    Just (True, parameterType, resultType) -> pure (Core.strict, parameterType, resultType)
    _ -> do
      parameterType <- Unify.fresh Core.typex
      resultType <- Unify.fresh Core.typex
      Unify.unify context position typex (parameterType -#> resultType)
      pure (Core.lazy, parameterType, resultType)
