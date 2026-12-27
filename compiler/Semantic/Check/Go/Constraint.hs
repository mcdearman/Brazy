{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A class constraint in a context, a class applied to a type variable and
-- then to other types, checked against the class's kind into what solving it
-- gives; a constraint that two types are equal, checked to be of one
-- kind; or a parameter the scheme names, whose own scheme is checked as
-- that of a function's parameter is.
module Semantic.Check.Go.Constraint where

import Control.Monad.ST (ST)
import Core.Tree.Type ((-#>))
import qualified Core.Tree.Type as Core
import qualified Core.Type.Substitute as Type.Substitute
import Data.Foldable (toList)
import Data.List.Reverse (List (Nil, (:>)))
import qualified Data.List.Reverse as Reverse
import qualified Data.Vector.Strict as Strict.Vector
import qualified Semantic.Check.Binding.Local as LocalBinding
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Context as Context
import qualified Semantic.Check.Go.Type as Type (check)
import {-# SOURCE #-} qualified Semantic.Check.Temporary.Scheme as Scheme (boxed, check, solve)
import qualified Semantic.Tree.Constraints as Semantic (Constraints (Strict))
import qualified Semantic.Tree.Scheme as Semantic (Scheme (..))
import Semantic.Index.Local (Index (Local))
import qualified Semantic.Index.Table.Local as Table.Local
import Semantic.Scope (Environment (..), Local)
import Semantic.Shift (shift)
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Constraint (Constraint (..))
import qualified Semantic.Tree.Constraint as Solved
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)
import Prelude hiding (head)

check ::
  Context s (Local ':+ scope) ->
  Constraint Position Resolve scope ->
  ST s (Unify.Solve s (Constraint Position Check scope))
check
  context@Context {localEnvironment}
  Constraint
    { startPosition,
      classx,
      head,
      arguments
    } = do
    universe <- Unify.fresh Core.universe
    target <- Unify.fresh (Core.typeWith universe)
    real <- Context.lookupKind startPosition context (shift classx)

    Unify.unify context startPosition (target -#> Core.constraint) real

    let check context kind (arguments :> argument) = do
          universe <- Unify.fresh Core.universe
          parameterType <- Unify.fresh (Core.typeWith universe)
          arguments <- check context (parameterType -#> kind) arguments
          argument <- Type.check context parameterType argument
          pure (arguments :> argument)
        check context kind Nil = case localEnvironment Table.Local.! Local head of
          LocalBinding.Wobbly {wobbly} -> do
            Unify.unify context startPosition kind wobbly
            pure Nil
          LocalBinding.Rigid {rigid} -> do
            Unify.unify context startPosition kind (Type.Substitute.logical rigid)
            pure Nil

    arguments <- Strict.Vector.fromList . toList <$> check context target (Reverse.fromList $ toList arguments)

    pure $ do
      arguments <- sequence arguments
      pure
        Solved.Constraint
          { startPosition,
            classx,
            head,
            arguments
          }
-- Two types said to be the same have to be of the same kind.
check context Equality {startPosition, left, right} = do
  universe <- Unify.fresh Core.universe
  kind <- Unify.fresh (Core.typeWith universe)
  left <- Type.check context kind left
  right <- Type.check context kind right
  pure $ do
    left <- left
    right <- right
    pure Solved.Equality {startPosition, left, right}
-- A parameter is held boxed, as what a function is given is, unless its
-- scheme is a type given evaluated, @!a@, which may be of any
-- representation: an @Int#@ is given as its bits.
check context Parameter {startPosition, name, scheme = written} = do
  scheme <- Scheme.check context written
  case written of
    Semantic.Scheme {parameters, constraints = Semantic.Strict} | null parameters -> pure ()
    _ -> Scheme.boxed context scheme
  pure $ do
    scheme <- Scheme.solve context scheme
    pure Solved.Parameter {startPosition, name, scheme}
