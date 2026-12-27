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
import Data.Foldable (for_)
import Error (schemeParametersUnbound)
import {-# SOURCE #-} Semantic.Check.Go.Expression (expressionPosition)
import qualified Semantic.Check.Parameters as Parameters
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

clauses ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.Definition Group Resolve scope ->
  ST s (Unify.Solve s (Solved.Definition Group Check scope))
clauses context typex definition =
  Parameters.wanted typex >>= \case
    -- Equations of a scheme that names parameters each take them all at
    -- once, before anything else, and are otherwise checked as the
    -- function they would be if the parameters were written with arrows.
    Just (count, inner) -> do
      for_ written $ \function ->
        let bound = parameters function
         in if bound < count then schemeParametersUnbound (position function) bound count else pure ()
      checked <- branches inner
      pure $ do
        clauses <- rebuild checked
        pure Solved.Uncurried {uncurriedCount = count, clauses}
    Nothing -> rebuild <$> branches typex
  where
    -- The clauses are branches, only one of which is taken.
    written = functions definition
    branches typex =
      let finals = [index == length written | index <- [1 .. length written]]
       in Linear.branches context (zipWith (Function.check context typex) finals written)
    functions = \case
      Semantic.Alternative {definition = function, alternative} -> function : functions alternative
      Semantic.Definition function -> [function]
      Semantic.Uncurried {} -> error "equations the resolver does not make"
    rebuild = \case
      [function] -> Solved.Definition <$> function
      function : rest -> do
        definition <- function
        alternative <- rebuild rest
        pure Solved.Alternative {definition, alternative}
      [] -> error "a definition with no clauses"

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
