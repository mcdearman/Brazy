-- |
-- Checking a definition by clauses, each clause against the same type.
module Semantic.Check.Go.Definition where

import Control.Monad.ST (ST)
import Semantic.Check.Context (Context, postponing)
import qualified Semantic.Check.Go.Function as Function
import qualified Semantic.Check.Linear as Linear
import Semantic.Layout (Group)
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.Definition as Semantic (Definition (..))
import qualified Semantic.Tree.Definition as Solved
import qualified Semantic.Unify as Unify

-- What is defined inside a definition and put off is checked when the rest
-- of the definition has been.
check ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.Definition Group Resolve scope ->
  ST s (Unify.Solve s (Solved.Definition Group Check scope))
check context typex definition = postponing context $ \context -> clauses context typex definition

clauses ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.Definition Group Resolve scope ->
  ST s (Unify.Solve s (Solved.Definition Group Check scope))
clauses context typex definition = do
  -- The clauses are branches, only one of which is taken.
  let written = functions definition
      finals = [index == length written | index <- [1 .. length written]]
  checked <- Linear.branches context (zipWith (Function.check context typex) finals written)
  pure (rebuild checked)
  where
    functions = \case
      Semantic.Alternative {definition = function, alternative} -> function : functions alternative
      Semantic.Definition function -> [function]
    rebuild = \case
      [function] -> Solved.Definition <$> function
      function : rest -> do
        definition <- function
        alternative <- rebuild rest
        pure Solved.Alternative {definition, alternative}
      [] -> error "a definition with no clauses"
