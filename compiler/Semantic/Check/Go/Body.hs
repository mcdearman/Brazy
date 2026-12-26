-- |
-- Checking the body of a right-hand side: one expression, or guards, each of
-- which gives something of the type wanted.
module Semantic.Check.Go.Body where

import Control.Monad.ST (ST)
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Linear as Linear
import Data.Foldable (toList)
import qualified Data.Strict.Vector1 as Strict.Vector1
import {-# SOURCE #-} qualified Semantic.Check.Go.Expression as Expression
import {-# SOURCE #-} qualified Semantic.Check.Go.Statements as Statements
import Semantic.Layout (Group)
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.Body as Semantic (Body (..))
import qualified Semantic.Tree.Body as Solved
import qualified Semantic.Unify as Unify

check ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.Body Group Resolve scope ->
  ST s (Unify.Solve s (Solved.Body Group Check scope))
check context typex = \case
  Semantic.Body expression -> do
    expression <- Expression.check context typex expression
    pure $ Solved.Body <$> expression
  -- Each guarded branch is a branch, only one of which is taken.
  Semantic.Guards statements -> do
    checked <- Linear.branches context (Statements.check context typex <$> toList statements)
    let statements' = Strict.Vector1.fromList' (head checked) (drop 1 checked)
    pure $ Solved.Guards <$> sequence statements'
