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
import Control.Monad (when)
import Data.Foldable (for_)
import Error (schemeParametersUnbound)
import {-# SOURCE #-} Semantic.Check.Go.Expression (expressionPosition)
import qualified Semantic.Tree.Body as Semantic (Body (..))
import qualified Semantic.Tree.Function as Semantic (Function (..))
import qualified Semantic.Tree.RightHandSide as Semantic (RightHandSide (..))
import Syntax.Position (Position)

-- What is defined inside a definition and put off is checked when the rest
-- of the definition has been.
check ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.Definition Group Resolve scope ->
  ST s (Unify.Solve s (Solved.Definition Group Check scope))
check context typex definition = postponing context $ \context -> clauses context typex definition

-- |
-- Check a definition of a scheme that names so many parameters, against the
-- function they would make if they were written with arrows (see
-- "Semantic.Check.Parameters"). Each equation binds them all, by position,
-- before anything else: they are bound by the first so many functions the
-- definition is, which take them with the evidence.
checkNaming ::
  Context s scope ->
  Int ->
  Unify.Type s scope ->
  Semantic.Definition Group Resolve scope ->
  ST s (Unify.Solve s (Solved.Definition Group Check scope))
checkNaming context count typex definition = do
  for_ (functions definition) $ \function ->
    let bound = parameters function
     in when (bound < count) $ schemeParametersUnbound (position function) bound count
  check context typex definition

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
    rebuild = \case
      [function] -> Solved.Definition <$> function
      function : rest -> do
        definition <- function
        alternative <- rebuild rest
        pure Solved.Alternative {definition, alternative}
      [] -> error "a definition with no clauses"

-- |
-- The equations of a definition.
functions :: Semantic.Definition layout stage scope -> [Semantic.Function layout stage scope]
functions = \case
  Semantic.Alternative {definition = function, alternative} -> function : functions alternative
  Semantic.Definition function -> [function]

-- |
-- How many parameters an equation binds.
parameters :: Semantic.Function layout stage scope -> Int
parameters = \case
  Semantic.Plain {} -> 0
  Semantic.Bound {function} -> 1 + parameters function

-- |
-- Where an equation is, as near as it says.
position :: Semantic.Function layout stage scope -> Position
position = \case
  Semantic.Bound {functionPosition} -> functionPosition
  Semantic.Plain {rightHandSide = Semantic.RightHandSide {body}} -> case body of
    Semantic.Body {body} -> expressionPosition body
    Semantic.Guards {} -> error "a definition with guards and no parameters"
