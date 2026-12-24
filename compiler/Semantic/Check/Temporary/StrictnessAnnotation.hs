{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- How strictly a constructor holds something, as its declaration says:
-- lazily, strictly, or with a levity given as a type, checked into a tree
-- of its own that is solved afterwards.
module Semantic.Check.Temporary.StrictnessAnnotation where

import Control.Monad.ST (ST)
import qualified Core.Tree.Type as Core
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Go.Type as Type
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.StrictnessAnnotation as Semantic
import qualified Semantic.Tree.StrictnessAnnotation as Solved
import Semantic.Tree.Type (Type)
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

data StrictnessAnnotation s scope
  = Lazy
  | Strict
  | Polymorphic
      { levity :: !(Unify.Solve s (Type Position Check scope))
      }

check :: Context s scope -> Semantic.StrictnessAnnotation Position Resolve scope -> ST s (StrictnessAnnotation s scope)
check context = \case
  Semantic.Lazy -> pure Lazy
  Semantic.Strict -> pure Strict
  Semantic.Polymorphic {levity} -> do
    levity <- Type.check context Core.levity levity
    pure Polymorphic {levity}

solve ::
  Context s scope ->
  StrictnessAnnotation s scope ->
  Unify.Solve s (Solved.StrictnessAnnotation Position Check scope)
solve _ = \case
  Lazy -> pure Solved.Lazy
  Strict -> pure Solved.Strict
  Polymorphic {levity} -> do
    levity <- levity
    pure Solved.Polymorphic {levity}
