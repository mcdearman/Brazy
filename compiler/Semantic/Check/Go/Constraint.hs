{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A class constraint in a context, a class applied to a type variable and
-- then to other types, checked against the class's kind into what solving it
-- gives. A constraint that two types are equal is not supported here.
module Semantic.Check.Go.Constraint where

import Control.Monad.ST (ST)
import Core.Tree.Type ((-#>))
import qualified Core.Tree.Type as Core
import qualified Core.Type.Substitute as Type.Substitute
import Data.Foldable (toList)
import Data.List.Reverse (List (Nil, (:>)))
import qualified Data.List.Reverse as Reverse
import qualified Data.Vector.Strict as Strict.Vector
import Error (unsupportedFeatureEqualityConstraints)
import qualified Semantic.Check.Binding.Local as LocalBinding
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Context as Context
import qualified Semantic.Check.Go.Type as Type (check)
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
check _ Equality {startPosition} = unsupportedFeatureEqualityConstraints startPosition
