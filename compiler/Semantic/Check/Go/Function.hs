-- |
-- Checking one clause of a function: the pattern of each parameter, one at
-- a time, and then the right-hand side, against what the function gives
-- once it has them all. Where the function's type gives a type with a
-- @forall@ of its own before the clause has had all its parameters, the
-- rest of the clause is checked as an expression of that type.
module Semantic.Check.Go.Function where

import Control.Monad.ST (ST)
import qualified Semantic.Check.Arrow as Arrow
import Semantic.Check.Context (Context)
import qualified Semantic.Check.Go.RightHandSide as RightHandSide
import qualified Semantic.Check.Linear as Linear
import qualified Semantic.Check.Temporary.Pattern as Pattern
import Semantic.Layout (Group)
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Combinators.Inferred (Inferred (Inferred, Solved))
import qualified Semantic.Tree.Function as Semantic (Function (..))
import qualified Semantic.Tree.Function as Solved
import qualified Semantic.Unify as Unify
import qualified Core.Type.Substitute as Type.Substitute
import qualified Data.Vector as Vector
import qualified Data.Vector.Strict as Strict.Vector
import Semantic.Scope (Environment ((:+)))
import qualified Semantic.Scope as Scope
import Semantic.Shift0 (shift)
import qualified Semantic.Tree.Alternative as Semantic (Alternative (..))
import qualified Semantic.Tree.Body as Semantic (Body (..))
import qualified Semantic.Tree.Declarations as Semantic (Declarations (..), Local (..))
import qualified Semantic.Tree.Expression as Semantic (Expression (..))
import Semantic.Tree.Pattern (Pattern)
import qualified Semantic.Tree.Pattern as Tree (Pattern (..))
import Error (clausePastForall)
import qualified Semantic.Tree.RightHandSide as Semantic (RightHandSide (..))
import Syntax.Position (Position)

-- |
-- Check a clause against the function's type. Whether it is the last
-- clause of the function is said, for a clause that is matched past a
-- forall (see 'cases').
check ::
  Context s scope ->
  Unify.Type s scope ->
  Bool ->
  Semantic.Function Group Resolve scope ->
  ST s (Unify.Solve s (Solved.Function Group Check scope))
check context typex final = \case
  Semantic.Plain {rightHandSide} -> do
    rightHandSide <- RightHandSide.check context typex rightHandSide
    pure $ do
      rightHandSide <- rightHandSide
      pure Solved.Plain {rightHandSide}
  Semantic.Bound {functionPosition, patternx, function} ->
    Unify.quantified typex >>= \case
      -- What the function gives once it has the parameters before this one
      -- has a forall of its own, as in @g :: Int -> forall a. Show a => a ->
      -- String; g n x = ...@ past @n@. What is left of the clause is a
      -- @\\case@ for each parameter that is left, which is checked as any
      -- expression of such a type is: the variables of the forall are rigid
      -- inside it, and what it requires is given.
      Just _
        | not final && fallible Semantic.Bound {functionPosition, levity = Inferred, patternx, function} -> clausePastForall functionPosition
        | otherwise -> check context typex final Semantic.Plain {rightHandSide = plain (cases functionPosition patternx function)}
      Nothing -> bound context typex final functionPosition patternx function

bound ::
  Context s scope ->
  Unify.Type s scope ->
  Bool ->
  Position ->
  Pattern Position Resolve scope ->
  Semantic.Function Group Resolve (Scope.Pattern ':+ scope) ->
  ST s (Unify.Solve s (Solved.Function Group Check scope))
bound context typex final functionPosition patternx function = do
    (patternx, levity, result) <- Arrow.bound context functionPosition typex patternx
    function <- check (Pattern.augment patternx context) (Type.Substitute.shift result) final function
    Linear.close context patternx
    Pattern.sealed context patternx [typex]
    pure $ do
      patternx <- Pattern.solve context patternx
      levity <- Unify.solve context functionPosition levity
      function <- function
      pure Solved.Bound {functionPosition, levity = Solved levity, patternx, function}

-- |
-- The rest of a clause, from one of its parameters on, as an expression: a
-- @\\case@ of one alternative for each parameter, the last of which leads
-- to the clause's right-hand side. A pattern that does not match there, or
-- a guard that is false, does not lead to the next clause, as it does
-- where a clause is checked as it is, so a clause other than the last is
-- only checked this way where neither can happen (see 'fallible').
cases ::
  Position ->
  Pattern Position Resolve scope ->
  Semantic.Function Group Resolve (Scope.Pattern ':+ scope) ->
  Semantic.Expression Group Resolve scope
cases startPosition parameter function =
  Semantic.LambdaCase
    { startPosition,
      levity = Inferred,
      cases = Strict.Vector.singleton Semantic.Alternative {parameter, rightHandSide = rest function}
    }
  where
    rest :: Semantic.Function Group Resolve scope' -> Semantic.RightHandSide Group Resolve scope'
    rest = \case
      Semantic.Plain {rightHandSide} -> rightHandSide
      Semantic.Bound {functionPosition, patternx, function} -> plain (cases functionPosition patternx function)

-- |
-- An expression as a right-hand side with no guards and no @where@.
plain :: Semantic.Expression Group Resolve scope -> Semantic.RightHandSide Group Resolve scope
plain expression =
  Semantic.RightHandSide
    { body = Semantic.Body {body = shift expression},
      declarations =
        Semantic.Local
          Semantic.Declarations
            { terms = Vector.empty,
              types = Vector.empty,
              typeExtras = Vector.empty,
              dataInstances = Vector.empty,
              classInstances = Vector.empty
            }
    }

-- |
-- Whether the rest of a clause can fail to match, so that the next clause
-- would be tried: whether a pattern in it can fail, or its right-hand side
-- has guards. A pattern that names what it is given, or a lazy one, cannot
-- fail; a constructor's can, even where it is the only one of its type,
-- as nothing is known here of types.
fallible :: Semantic.Function Group Resolve scope -> Bool
fallible = \case
  Semantic.Plain {rightHandSide = Semantic.RightHandSide {body}} -> case body of
    Semantic.Guards {} -> True
    Semantic.Body {} -> False
  Semantic.Bound {patternx, function} -> refutable patternx || fallible function
  where
    refutable :: Pattern Position Resolve scope' -> Bool
    refutable = \case
      Tree.Wildcard {} -> False
      Tree.Match {irrefutable} -> not irrefutable
      Tree.Unwrap {patternx} -> refutable patternx
      Tree.Signature {patternx} -> refutable patternx
