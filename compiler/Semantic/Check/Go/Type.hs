{-# LANGUAGE_HAZY UnorderedRecords #-}

module Semantic.Check.Go.Type where

import Control.Monad.ST (ST)
import Core.Tree.Type ((-#>))
import qualified Core.Tree.Type as Core
import qualified Core.Type.Substitute as Type.Substitute
import Error (partialSynonym, uncheckable, universeMustBeSmall, unsupportedFeatureStrictFunctions)
import qualified Semantic.Check.Binding.Local as LocalBinding (LocalBinding (..))
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Context as Context
import qualified Semantic.Index.Table.Local as Local.Table
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Type (Type (..))
import qualified Semantic.Tree.Type as Solved
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

checkCount ::
  Context s scope ->
  Int ->
  Unify.Type s scope ->
  Type Position Resolve scope ->
  ST s (Unify.Solve s (Type Position Check scope))
checkCount context count kind = \case
  Call {startPosition, function, argument} -> do
    level <- Unify.fresh Core.universe
    parameterType <- Unify.fresh (Core.typeWith level)
    function <- checkCount context (count + 1) (parameterType -#> kind) function
    argument <- check context parameterType argument
    pure $ do
      function <- function
      argument <- argument
      pure $ Solved.Call {startPosition, function, argument}
  Constructor {startPosition, constructorPosition, constructor} -> do
    kind' <- Context.lookupKind constructorPosition context constructor
    Unify.unify context constructorPosition kind kind'
    synonym <- Context.lookupSynonym context constructor
    if
      | Solved.Synonym expected _ <- synonym,
        expected > count ->
          partialSynonym startPosition
      | otherwise -> pure ()

    pure $ pure Constructor {startPosition, constructorPosition, constructor, synonym}
  typex -> check context kind typex

check ::
  Context s scope ->
  Unify.Type s scope ->
  Type Position Resolve scope ->
  ST s (Unify.Solve s (Type Position Check scope))
check context@Context {localEnvironment} kind = \case
  Variable {startPosition, variable} -> case localEnvironment Local.Table.! variable of
    LocalBinding.Rigid {rigid}
      | rigid <- Type.Substitute.logical rigid -> do
          Unify.unify context startPosition kind rigid
          pure $ pure Variable {startPosition, variable}
    LocalBinding.Wobbly {wobbly} -> do
      Unify.unify context startPosition kind wobbly
      pure $ pure Variable {startPosition, variable}
  typex@Constructor {} ->
    checkCount context 0 kind typex
  Tuple {startPosition, elements} -> do
    elements <- traverse (check context Core.typex) elements
    Unify.unify context startPosition kind Core.typex
    pure $ do
      elements <- sequence elements
      pure $ Solved.Tuple {startPosition, elements}
  typex@Call {} ->
    checkCount context 0 kind typex
  Function {startPosition, parameter, operatorPosition, result} -> do
    level <- Unify.fresh Core.universe
    level' <- Unify.fresh Core.universe
    parameter <- check context (Core.typeWith level) parameter
    result <- check context (Core.typeWith level') result
    Unify.unify context operatorPosition (Core.typeWith level') kind
    pure $ do
      parameter <- parameter
      result <- result
      pure Solved.Function {startPosition, operatorPosition, parameter, result}
  List {startPosition, element} -> do
    element <- check context Core.typex element
    Unify.unify context startPosition kind Core.typex
    pure $ do
      element <- element
      pure Solved.List {startPosition, element}
  SmallType {startPosition} -> do
    Unify.unify context startPosition kind Core.kind
    pure $ pure SmallType {startPosition}
  StrictFunction {operatorPosition} ->
    unsupportedFeatureStrictFunctions operatorPosition
  LiftedList {startPosition, items} -> do
    inner <- Unify.fresh Core.typex
    Unify.unify context startPosition kind (Core.list inner)
    items <- traverse (check context inner) items
    pure $ do
      items <- sequence items
      pure LiftedList {startPosition, items}
  Type {startPosition, universe} -> case universe of
    Small {} -> do
      Unify.unify context startPosition kind Core.kind
      pure $ pure SmallType {startPosition}
    _ -> universeMustBeSmall startPosition
  Constraint {startPosition} -> do
    Unify.unify context startPosition kind Core.kind
    pure $ pure Constraint {startPosition}
  Small {startPosition} -> uncheckable startPosition
  Large {startPosition} -> uncheckable startPosition
  Universe {startPosition} -> uncheckable startPosition
  Levity {startPosition} -> do
    Unify.unify context startPosition kind Core.kind
    pure $ pure Levity {startPosition}
