-- |
-- Polymorphic types while types are checked. 'instanciate' gives a use of
-- one fresh unknowns for its type variables and evidence for its
-- constraints; 'generalizeBody' makes the unknowns left in a checked body
-- into the type variables of a polymorphic type, with what is asked of
-- them as its constraints.
module Semantic.Unify.Forall where

import qualified Semantic.Check.Binding.Linear as Linearity
import Control.Monad (zipWithM, zipWithM_)
import Control.Monad.ST (ST)
import qualified Core.Substitute as Substitute
import Core.Tree.Constraint (ConstraintF (..))
import Core.Tree.Constraints (ConstraintsF (..))
import qualified Core.Tree.Constraints as Constraints (ConstraintsF (..), ParameterF (..), parameters)
import Error (schemeParametersBare)
import Core.Tree.Forall (ForallOver (..))
import Core.Tree.Instanciation (InstanciationF (..), StrategyF (..))
import Core.Tree.Type (TypeF (Logical, Variable))
import qualified Core.Tree.Type as Type (lazy, strict)
import qualified Core.Tree.TypeLambda as Simple (TypeLambdaOver (..))
import qualified Core.Type.Substitute as Type.Substitute
import Data.Foldable (for_, toList, traverse_)
import qualified Data.Kind as Kind
import Data.List (nub)
import qualified Data.Map as Map
import Data.Maybe (catMaybes, isNothing)
import Data.STRef (STRef, readSTRef, writeSTRef)
import Data.Traversable (for)
import qualified Data.Vector as Vector
import qualified Data.Vector.Strict as Strict
import qualified Data.Vector.Strict as Strict.Vector
import Semantic.Check.Context (Context (..), shiftDefaulting)
import Semantic.Check.Binding.Local (shiftEquality)
import Semantic.Check.Mask (Erasure (Known))
import qualified Semantic.Check.Mask as Mask
import qualified Semantic.Index.Evidence as Index.Evidence (assumed)
import qualified Semantic.Index.Local as Local
import qualified Semantic.Index.Table.Local as Table.Local
import qualified Semantic.Index.Table.Term as Table.Term
import qualified Semantic.Index.Table.Type as Table.Type
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment (..), Singleton (..))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import qualified Semantic.Unify.Evidence as Evidence (unify)
import qualified Core.Tree.Evidence as Evidence (EvidenceF (..))
import Semantic.Unify.Generalizable (Collected (..), Collector (..), Generalizable (..))
import Semantic.Unify.Instanciation (Instanciation)
import Semantic.Unify.Solve (Solve (..), solve, solveWith)
import Semantic.Unify.Type
  ( Box (..),
    Delay (..),
    Logical (..),
    mark,
    telescope,
    unify,
    unshift,
  )
import Semantic.Unify.Type1 (constrainWith)
import Semantic.Unify.Zonk (Zonker (..), zonk)
import Syntax.Position (Position)
import Prelude hiding (Functor, map)

type Forall s scope = ForallOver TypeF (Logical s scope) scope

substitute ::
  (Type.Substitute.Functor typef) =>
  Strict.Vector (TypeF logicalType scope) ->
  typef logicalType (Scope.Local ':+ scope) ->
  typef logicalType scope
substitute replacements =
  Type.Substitute.map
    Type.Substitute.Category
      { mapType = id,
        category = Substitute.SubstituteLocal Shift.Id (Substitute.Types replacements) Singleton
      }

-- |
-- A use of a scheme, which is not given the parameters it names: one that
-- names any is refused, as a use without them.
instanciate ::
  (Type.Substitute.Functor typef) =>
  Context s scope ->
  Position ->
  ForallOver typef (Logical s scope) scope ->
  ST s (typef (Logical s scope) scope, Instanciation s scope)
instanciate context position scheme = do
  (typex, instanciation, given) <- instanciateWith context position scheme
  case given of
    [] -> pure (typex, instanciation)
    _ -> schemeParametersBare position (length given)

-- |
-- A use of a scheme: fresh unknowns for its type variables, evidence for
-- what it requires, and the schemes of the parameters it names, which the
-- use gives, in terms of the unknowns.
instanciateWith ::
  (Type.Substitute.Functor typef) =>
  Context s scope ->
  Position ->
  ForallOver typef (Logical s scope) scope ->
  ST s (typef (Logical s scope) scope, Instanciation s scope, [Forall s scope])
instanciateWith context position ForallOver {parameters, constraints, equations, result} = do
  fresh <- telescope (\kind -> Unsolved {kind, constraints = Map.empty, erasure = Mask.Erased}) parameters
  -- What the scheme says are the same type are made the same for this use,
  -- as anything else that has to be the same is.
  for_ equations $ \(left, right) ->
    unify context position (substitute fresh left) (substitute fresh right)
  strategy <- case constraints of
    Constraints constraints _ -> do
      evidence <- for constraints $ \Constraint {classx, head, arguments} -> do
        head <- pure $ fresh Strict.Vector.! head
        arguments <- pure $ toList $ fmap (substitute fresh) arguments
        constrainWith context position classx head arguments
      pure $ Instanciation evidence
    Value {levity} -> do
      mark context position Known levity
      pure Mono {levity}
  let given = [substitute fresh scheme | Constraints.Parameter {scheme} <- Constraints.parameters constraints]
  pure $ (substitute fresh result, fresh ::<> strategy, given)

newtype Generalize typex s scopes = Generalize
  { runGeneralize ::
      forall scope.
      Context s (scope ':+ scopes) ->
      ST s (typex s (scope ':+ scopes))
  }

type Body ::
  (Kind.Type -> Environment -> Kind.Type) ->
  (Environment -> Kind.Type) ->
  Kind.Type ->
  Environment ->
  Kind.Type
data Body typef term s scope = (:::)
  { typex :: !(typef (Logical s scope) scope),
    term :: !(Solve s (term scope))
  }

infix 5 :::

--
-- A type that is still unknown and has something required of it is made a
-- variable too, with what is required of it, if the caller allows: then
-- what was waiting for the evidence is given what the type made here
-- assumes. Otherwise the unknown is left to whatever is outside to work
-- out, and what is made here does not vary in it.
generalizeBody ::
  (Generalizable typex) =>
  Position ->
  Context s scope ->
  -- | Whether a type that something is required of may become a variable.
  -- It is asked after the body is checked.
  ST s Bool ->
  -- | Whether any type becomes a variable at all. If not, what is made is
  -- of one type, which whatever is outside works out.
  Bool ->
  Generalize (Body typex term) s scope ->
  ST s (Body (ForallOver typex) (Simple.TypeLambdaOver term) s scope)
generalizeBody position context requiring varying (Generalize run) = do
  let inner = case context of
        Context {termEnvironment, localEnvironment, typeEnvironment, equalities, defaulting, generalising, warnings, settling, linearity} ->
          Context
            { termEnvironment = Table.Term.Local termEnvironment,
              localEnvironment = Table.Local.Local Vector.empty localEnvironment,
              typeEnvironment = Table.Type.Local typeEnvironment,
              equalities = shiftEquality <$> equalities,
              defaulting = shiftDefaulting defaulting,
              generalising,
              warnings,
              settling,
              linearity = Linearity.shift linearity
            }
  typex ::: term <- run inner
  allowed <- requiring
  direct <- collect (Collector Mask.Runtime) typex
  -- Only what is required of a type by itself is made part of the type that
  -- is made here: what is required of a type given other types is not, and
  -- is left as it was.
  plain <- and <$> traverse simple direct
  let requiring = allowed && plain && varying
      candidates = direct
  traverse_ (shiftUnwanted requiring) candidates
  boxes <- nub . catMaybes <$> traverse (selectBox requiring) candidates
  parameters <- Strict.Vector.fromList <$> traverse parameter boxes
  required <- concat <$> zipWithM requirements [0 ..] boxes
  zipWithM_ writeVariable [0 ..] boxes
  result <- zonk Zonker Shift0.Id typex
  assumed <- for (zip [0 ..] required) $ \(index, (classx, head, Delay {arguments, evidence})) -> do
    Evidence.unify inner position evidence $
      Evidence.Variable
        { variable = Index.Evidence.assumed index,
          instanciation = Strict.Vector.empty ::<> Mono {levity = Type.strict}
        }
    arguments <- traverse (zonk Zonker Shift0.Id) arguments
    pure Constraint {classx = Type2.unlocal classx, head, arguments = Strict.Vector.fromList arguments}
  let constraints
        | null assumed = Constraints.Value {levity = Type.lazy}
        | otherwise = Constraints.Constraints (Strict.Vector.fromList assumed) Strict.Vector.empty
  pure $
    ForallOver
      { parameters,
        constraints,
        equations = Strict.Vector.empty,
        result
      }
      ::: do
        parameters <- traverse (solveWith context Shift0.Shift position) parameters
        constraints <- solve context position constraints
        result <- term
        pure
          Simple.TypeLambdaOver
            { parameters,
              constraints,
              result
            }
  where
    -- Whether whatever is required of a type is required of it alone. A
    -- class asked of a region that the type is part of is not: it waits
    -- for the rest of the region, outside.
    simple :: Collected s (scope ':+ scopes) -> ST s Bool
    simple = \case
      Collect reference ->
        readSTRef reference >>= \case
          Unsolved {constraints} ->
            pure $ and [null arguments && isNothing ofRegion | delays <- Map.elems constraints, Delay {arguments, ofRegion} <- delays]
          Solved {} -> pure True
          Skolem {} -> pure True
      Reach {} -> pure True
    -- What is required of a type that is to be a variable: each class, with
    -- which variable it is and what was waiting for the evidence.
    requirements ::
      Int ->
      STRef s (Box s (Scope.Local ':+ scopes)) ->
      ST s [(Type2.Index (Scope.Local ':+ scopes), Int, Delay s (Scope.Local ':+ scopes))]
    requirements head reference =
      readSTRef reference >>= \case
        Unsolved {constraints} ->
          pure [(classx, head, delay) | (classx, delays) <- Map.toList constraints, delay <- delays]
        Solved {} -> pure []
        Skolem {} -> pure []
    shiftUnwanted :: Bool -> Collected s (scope ':+ scopes) -> ST s ()
    shiftUnwanted requiring = \case
      Collect reference ->
        readSTRef reference >>= \case
          Unsolved {kind, constraints}
            | varying, null constraints || requiring -> do
                _ <- unshift fail fail kind
                pure ()
            | otherwise -> do
                _ <- unshift fail fail $ Logical (Box reference)
                pure ()
            where
              fail :: a
              fail = error "unsink can't fail"
          Solved {} -> pure ()
          Skolem {} -> pure ()
      Reach {} -> pure ()
    selectBox :: Bool -> Collected s (scope ':+ scopes) -> ST s (Maybe (STRef s (Box s (scope ':+ scopes))))
    selectBox requiring = \case
      Collect reference ->
        readSTRef reference >>= \case
          Unsolved {constraints}
            | not varying -> pure Nothing
            | null constraints || requiring -> pure $ Just reference
            | otherwise -> error "select box with unsolved"
          Solved {} -> pure Nothing
          Skolem {} -> pure Nothing
      Reach {} -> pure Nothing
    -- The kind of a variable made here is of the types outside, and names
    -- none of the variables made with it.
    parameter :: STRef s (Box s (scope' ':+ scope)) -> ST s (TypeF (Logical s scope) (Scope.Local ':+ scope))
    parameter reference =
      readSTRef reference >>= \case
        Unsolved {kind} -> Shift.shift <$> unshift fail fail kind
          where
            fail :: a
            fail = error "parameter can't fail"
        Solved {} -> error "bad kind"
        Skolem {} -> error "bad kind"
    writeVariable :: Int -> STRef s (Box s (Scope.Local ':+ scopes)) -> ST s ()
    writeVariable variable reference =
      writeSTRef reference $ Solved $ Variable $ Local.Local variable

type MapForall ::
  (Kind.Type -> Environment -> Kind.Type) ->
  (Kind.Type -> Environment -> Kind.Type) ->
  Kind.Type
newtype MapForall typef typef'
  = MapForall (forall s scope scope'. typef (Logical s scope') scope -> typef' (Logical s scope') scope)

mapForall ::
  MapForall typef typef' ->
  ForallOver typef (Logical s scope) scope ->
  ForallOver typef' (Logical s scope) scope
mapForall (MapForall map) ForallOver {parameters, constraints, equations, result} =
  ForallOver
    { parameters,
      constraints,
      equations,
      result = map result
    }
