{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- A type as written, checked against a kind into what solving it gives.
-- Inside types that are checked together, a name for a type is looked into
-- and checked as if it were written out, since what it was found to be may
-- wait for those very types.
module Semantic.Check.Go.Type where

import qualified Semantic.Check.Binding.Linear as Linearity
import Control.Monad.ST (ST)
import Core.Tree.Type ((-#>))
import qualified Core.Tree.Type as Core
import qualified Core.Type.Substitute as Type.Substitute
import Data.Traversable (for)
import qualified Data.Strict.Maybe as Strict (Maybe (..))
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Vector.Strict as Strict.Vector (toLazy)
import Error
  ( cyclicalTypeChecking,
    partialSynonym,
    uncheckable,
    universeMustBeSmall,
  )
import qualified Semantic.Check.Binding.Local as LocalBinding (Equality (Expanding), LocalBinding (..), shiftEquality)
import Semantic.Check.Context (Context (..), shiftDefaulting)
import qualified Semantic.Check.Context as Context
import {-# SOURCE #-} qualified Semantic.Check.Temporary.Scheme as Scheme (boxed, check, solve)
import qualified Semantic.Check.Temporary.TypePattern as Unsolved (TypePattern (..))
import qualified Semantic.Index.Table.Local as Local.Table
import qualified Semantic.Index.Table.Term as Term.Table (Table (..))
import qualified Semantic.Index.Table.Type as Type.Table (Table (..))
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Label.Binding.Local as Label
import Semantic.Scope (Environment (..))
import qualified Semantic.Scope as Scope (Local)
import qualified Semantic.Shift0 as Shift0
import qualified Semantic.Tree.Synonym as Synonym (Synonym (..), SynonymBody (..))
import qualified Semantic.Tree.TypePattern as Semantic.TypePattern (TypePattern (..))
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
  -- One of the types that are being checked together, called the way it
  -- is from outside them: what a name for a type stands for calls it so.
  Constructor {startPosition, constructorPosition, constructor}
    | Just kind' <- Context.grouped context constructor -> do
        Unify.unify context constructorPosition kind kind'
        pure $ pure Constructor {startPosition, constructorPosition, constructor, synonym = Solved.NoSynonym}
  -- A name for a type, met inside types that are being checked together.
  -- What the name was found to be cannot be asked: finding that may wait
  -- for these very types, as when
  --
  -- > type Type s = TypeF (Logical s)
  -- > data Logical s = Box (Box s)
  -- > data Box s = Solved (Type s)
  --
  -- So what the name stands for is checked here, as if it were written
  -- out, and the name is kept with what that came to.
  Constructor {startPosition, constructorPosition, constructor}
    | Just (_ Synonym.::: Synonym.SynonymBody {parameters, synonym = body}) <-
        Context.lookupSource context constructor -> do
        if length parameters > count then partialSynonym startPosition else pure ()
        if Context.expanding context constructor then cyclicalTypeChecking constructorPosition else pure ()
        universe <- Unify.fresh Core.universe
        wobbly <- for parameters $ \Semantic.TypePattern.TypePattern {name, position} -> do
          level <- Unify.fresh Core.universe
          typex <- Unify.fresh (Core.typeWith level)
          pure Unsolved.TypePattern {name, kind = Strict.Nothing, typex, position}
        target <- Unify.fresh (Core.typeWith universe)
        Unify.unify context constructorPosition kind (foldr ((-#>) . Unsolved.typex) target wobbly)
        let inner = inside constructor wobbly context
        body <- check inner (Type.Substitute.shift target) body
        pure $ do
          body <- body
          let synonym = Solved.Synonym (length parameters) (Core.simplify body)
          pure Constructor {startPosition, constructorPosition, constructor, synonym}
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

-- |
-- What a name for a type stands for is checked where its parameters are
-- types that are not known yet, and where meeting the name again is known
-- for the circle it is.
inside ::
  Type2.Index scope ->
  Strict.Vector (Unsolved.TypePattern s scope) ->
  Context s scope ->
  Context s (Scope.Local ':+ scope)
inside constructor parameters Context {termEnvironment, localEnvironment, typeEnvironment, equalities, defaulting, generalising, warnings, settling, linearity} =
  Context
    { termEnvironment = Term.Table.Local termEnvironment,
      localEnvironment = Local.Table.Local (fmap wobbly (Strict.Vector.toLazy parameters)) localEnvironment,
      typeEnvironment = Type.Table.Local typeEnvironment,
      equalities = LocalBinding.Expanding (Shift0.map Shift0.Shift constructor) : (LocalBinding.shiftEquality <$> equalities),
      defaulting = shiftDefaulting defaulting,
      generalising,
      warnings,
      settling,
      linearity = Linearity.shift linearity
    }
  where
    wobbly Unsolved.TypePattern {name, typex} =
      LocalBinding.Wobbly
        { label = Label.LocalBinding {name},
          wobbly = Type.Substitute.shift typex
        }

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
  Function {startPosition, parameter, operatorPosition, multiplicity, result} -> do
    level <- Unify.fresh Core.universe
    level' <- Unify.fresh Core.universe
    parameter <- check context (Core.typeWith level) parameter
    multiplicity <- traverse (check context Core.multiplicity) multiplicity
    result <- check context (Core.typeWith level') result
    Unify.arrow context startPosition level level' kind
    pure $ do
      parameter <- parameter
      multiplicity <- sequence multiplicity
      result <- result
      pure Solved.Function {startPosition, operatorPosition, parameter, multiplicity, result}
  List {startPosition, element} -> do
    element <- check context Core.typex element
    Unify.unify context startPosition kind Core.typex
    pure $ do
      element <- element
      pure Solved.List {startPosition, element}
  SmallType {startPosition} -> do
    Unify.unify context startPosition kind Core.kind
    pure $ pure SmallType {startPosition}
  StrictFunction {startPosition, parameter, operatorPosition, multiplicity, result} -> do
    parameter <- keptAnyhow context parameter
    multiplicity <- traverse (check context Core.multiplicity) multiplicity
    result <- keptAnyhow context result
    Unify.unify context operatorPosition Core.typex kind
    pure $ do
      parameter <- parameter
      multiplicity <- sequence multiplicity
      result <- result
      pure Solved.StrictFunction {startPosition, operatorPosition, parameter, multiplicity, result}
  SchemeFunction {startPosition, parameterScheme, operatorPosition, multiplicity, result} -> do
    parameterScheme <- Scheme.check context parameterScheme
    Scheme.boxed context parameterScheme
    multiplicity <- traverse (check context Core.multiplicity) multiplicity
    result <- keptAnyhow context result
    Unify.unify context operatorPosition Core.typex kind
    pure $ do
      parameterScheme <- Scheme.solve context parameterScheme
      multiplicity <- sequence multiplicity
      result <- result
      pure Solved.SchemeFunction {startPosition, operatorPosition, parameterScheme, multiplicity, result}
  Anonymous {startPosition, existential, inner} -> do
    inner <- check context Core.typex inner
    Unify.unify context startPosition Core.typex kind
    pure $ do
      inner <- inner
      pure Solved.Anonymous {startPosition, existential, inner}
  Parameters {startPosition, count, inner} -> do
    inner <- check context Core.typex inner
    Unify.unify context startPosition Core.typex kind
    pure $ do
      inner <- inner
      pure Solved.Parameters {startPosition, count, inner}
  Quantified {startPosition, scheme} -> do
    scheme <- Scheme.check context scheme
    Unify.unify context startPosition Core.typex kind
    pure $ do
      scheme <- Scheme.solve context scheme
      pure Solved.Quantified {startPosition, scheme}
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
  Represented {startPosition, representation} -> do
    Unify.unify context startPosition kind Core.kind
    representation <- check context Core.representation representation
    pure $ do
      representation <- representation
      pure Represented {startPosition, representation}
  Representation {startPosition} -> do
    Unify.unify context startPosition kind Core.kind
    pure $ pure Representation {startPosition}
  Constraint {startPosition} -> do
    Unify.unify context startPosition kind Core.kind
    pure $ pure Constraint {startPosition}
  Small {startPosition} -> uncheckable startPosition
  Large {startPosition} -> uncheckable startPosition
  Universe {startPosition} -> uncheckable startPosition
  Levity {startPosition} -> do
    Unify.unify context startPosition kind Core.kind
    pure $ pure Levity {startPosition}
  Multiplicity {startPosition} -> do
    Unify.unify context startPosition kind Core.kind
    pure $ pure Multiplicity {startPosition}

-- |
-- Check a type of values that may be kept in any way: what a function is
-- given evaluated, or what it gives.
keptAnyhow ::
  Context s scope ->
  Type Position Resolve scope ->
  ST s (Unify.Solve s (Type Position Check scope))
keptAnyhow context typex = do
  representation <- Unify.fresh Core.representation
  check context (Core.represented representation) typex
