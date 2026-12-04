-- | This module exists purely to work around `.hs-boot` module limitations.
-- Here, `constrain` returns evidence so it would make the `.hs-boot` modules
-- of `Semantic.Unify.Type` and `Semantic.Unify.Evidence` mutually recursive,
-- which GHC doesn't allow.
module Semantic.Unify.Type1 where

import Control.Monad.ST (ST)
import qualified Core.Evidence.Substitute as Evidence.Substitute
import qualified Core.Tree.Constraint as Simple (argument)
import qualified Core.Tree.Constraint as Simple.Constraint
import Core.Tree.Constraints (ConstraintsF (..))
import qualified Core.Tree.Evidence as Evidence (EvidenceF (..))
import Core.Tree.Forall (ForallOver (..))
import qualified Core.Tree.Forall as Header (Instance (..))
import Core.Tree.Instanciation (InstanciationF (Instanciation))
import qualified Core.Tree.Instanciation as Instanciation (InstanciationF (..))
import Core.Tree.Type (TypeF (..), (#))
import qualified Core.Type.Substitute as Substitute.Type
import Data.Foldable (toList, traverse_)
import qualified Data.Map as Map
import Data.STRef (newSTRef, readSTRef, writeSTRef)
import Data.Traversable (for)
import qualified Data.Vector.Strict as Strict.Vector
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Context as Context
import qualified Semantic.Check.Binding.Local as Local (Constraint (..), Equality (..), LocalBinding (..))
import Semantic.Check.Binding.Type (TypeBinding (TypeBinding))
import qualified Semantic.Check.Binding.Type as TypeBinding
import qualified Semantic.Index.Evidence as Evidence (Index (..))
import qualified Semantic.Index.Table.Local as Local.Table
import qualified Semantic.Index.Table.Type as Type.Table
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Shift0 as Shift0
import qualified Semantic.Unify.Builtin as Builtin (constrain)
import {-# SOURCE #-} Semantic.Unify.Error (Error (..), abort)
import Semantic.Unify.Evidence (Evidence)
import qualified Semantic.Unify.Evidence as Evidence (Box (..), Logical (..))
import Semantic.Unify.Type
  ( Box (..),
    Delay (..),
    Logical (..),
    Type,
    alikeAll,
    compared,
    equated,
    equatedHidden,
    firstM,
    fresh,
    hidden,
    sameAll,
    typeCheck,
    unify,
    unshift,
  )
import Control.Monad (filterM)
import qualified Core.Tree.Type as Simple (Type)
import Data.Foldable (for_)
import qualified Core.Builtin (index)
import qualified Core.Tree.Class as Class (Class (..))
import Core.Tree.TypeDeclaration (assumeClass)
import Data.List (find)
import Data.Maybe (isJust)
import Syntax.Position (Position)
import Prelude hiding (Functor, head, map)

constrain ::
  Context s scope ->
  Position ->
  Type2.Index scope ->
  Type s scope ->
  ST s (Evidence s scope)
constrain context position classx term = constrainWith context position classx term []

constrainWith ::
  forall s scope.
  Context s scope ->
  Position ->
  Type2.Index scope ->
  Type s scope ->
  [Type s scope] ->
  ST s (Evidence s scope)
constrainWith context_ position classx_ term_ arguments_ = constrainWith context_ classx_ term_ arguments_
  where
    constrainWith ::
      forall scope.
      Context s scope ->
      Type2.Index scope ->
      Type s scope ->
      [Type s scope] ->
      ST s (Evidence s scope)
    constrainWith context@Context {equalities, localEnvironment} classx term arguments = do
      -- What a match that this is inside says holds, holds. So does what
      -- is known of a type variable that a match says is this type: what
      -- was required of the variable is had of the type.
      let whole = foldl (#) term arguments
          known = [(subject, evidence) | Local.Given classx' subject evidence <- equalities, classx' == classx]
          told =
            [ (foldl (#) typex (Substitute.Type.logical <$> toList arguments'), Evidence.Substitute.logical evidence)
            | Local.Equality index typex <- equalities,
              Local.Rigid {constraints} <- [localEnvironment Local.Table.! index],
              Just candidates <- [Map.lookup classx constraints],
              Local.Constraint {arguments = arguments', evidence} <- candidates
            ]
      given <- firstM (\(subject, _) -> compared False subject whole) (known ++ told)
      case given of
        Just (_, evidence) -> pure evidence
        Nothing ->
          hidden term >>= \case
            -- Of a type that stands for itself alone, only what is known
            -- of it where this is can be had.
            Just logical
              | Just known <- equatedHidden context logical -> constrainWith context classx known arguments
              | otherwise -> abort position (Constrain context_ classx_ term_ arguments_)
            Nothing -> plainly context classx term arguments
    plainly ::
      forall scope.
      Context s scope ->
      Type2.Index scope ->
      Type s scope ->
      [Type s scope] ->
      ST s (Evidence s scope)
    plainly context classx term@(Logical (Box reference)) arguments =
      readSTRef reference >>= \case
        Solved term -> constrainWith context classx term arguments
        Skolem {} -> error "plain constraint of a type that stands for itself"
        Unsolved {kind, constraints, erasure} -> do
          case Map.lookup classx constraints of
            Nothing -> do
              universe <- fresh Universe
              target <- fresh (Type universe)
              real <- Context.lookupKind position context classx
              unify context position (Function target Constraint) real

              typeCheck context position target (foldl (#) term arguments)
              logical <- newSTRef Evidence.Unsolved {subject = Just term}
              let delay = Delay {arguments, evidence = Evidence.Logical (Evidence.Box logical)}
              writeSTRef reference $! Unsolved {kind, constraints = Map.insert classx [delay] constraints, erasure}
              pure $ Evidence.Logical (Evidence.Box logical)
            -- The class is asked of the variable already. If it is asked
            -- of it given these same arguments, this is the same question.
            -- Otherwise it is one more.
            Just delays -> do
              found <- firstM (\Delay {arguments = arguments'} -> sameAll arguments arguments') delays
              case found of
                Just Delay {evidence} -> pure evidence
                Nothing -> do
                  logical <- newSTRef Evidence.Unsolved {subject = Just term}
                  let delay = Delay {arguments, evidence = Evidence.Logical (Evidence.Box logical)}
                  writeSTRef reference $!
                    Unsolved {kind, constraints = Map.insert classx (delays ++ [delay]) constraints, erasure}
                  pure $ Evidence.Logical (Evidence.Box logical)
    plainly context classx (Logical (Shift logical)) arguments = do
      arguments <- traverse (unshift context position) arguments
      let quit = abort position $ Unshift context (Constructor classx)
      classx <- Type2.partialUnshift quit classx
      Evidence.Substitute.shift Shift0.Shift <$> constrainWith (Shift0.unshift context) classx (Logical logical) arguments
    plainly context@Context {localEnvironment} classx (Variable index) arguments
      | Local.Rigid {constraints} <- localEnvironment Local.Table.! index,
        Just known <- Map.lookup classx constraints,
        candidates@(_ : _) <-
          [ ([Substitute.Type.logical argument | argument <- toList arguments'], evidence)
          | Local.Constraint {arguments = arguments', evidence} <- known,
            length arguments' == length arguments,
            not (everywhere (toList arguments'))
          ] = do
          -- What is known of the variable may be known for several lists of
          -- arguments. The one that is meant is the one these arguments can
          -- be: if only one can, they are made to be it.
          let use (arguments', evidence) = do
                traverse_ (uncurry $ unify context position) (zip arguments arguments')
                pure (Evidence.Substitute.logical evidence)
              quit = abort position (Constrain context_ classx_ term_ arguments_)
          case candidates of
            [only] -> use only
            _ -> do
              exact <- filterM (sameAll arguments . fst) candidates
              possible <- filterM (alikeAll arguments . fst) candidates
              case (exact, possible) of
                (first : _, _) -> use first
                ([], [only]) -> use only
                _ -> quit
    -- What is known of the variable may be known of it given every type
    -- that has the class: then it is known of it given this type, if this
    -- type has the class, and the evidence is made of the evidence for
    -- that.
    plainly context@Context {localEnvironment} classx (Variable index) arguments@(_ : _)
      | Local.Rigid {constraints} <- localEnvironment Local.Table.! index,
        Just known <- Map.lookup classx constraints,
        (before, evidence) : _ <-
          [ ([Substitute.Type.logical argument | argument <- init (toList arguments')], evidence)
          | Local.Constraint {arguments = arguments', evidence} <- known,
            length arguments' == length arguments,
            everywhere (toList arguments')
          ] = do
          traverse_ (uncurry $ unify context position) (zip (init arguments) before)
          given <- constrainWith context classx (last arguments) []
          pure Evidence.Applied {function = Evidence.Substitute.logical evidence, arguments = [given]}
    -- A variable that is known here to be some type is asked as that type.
    plainly context classx (Variable index) arguments
      | Just known <- equated context index = constrainWith context classx known arguments
    plainly context@Context {typeEnvironment} (Type2.Index classx) (Constructor index) arguments
      | TypeBinding {classInstances} <- typeEnvironment Type.Table.! classx,
        Just instancex <- Map.lookup index classInstances = do
          ForallOver {constraints = dependencies, result = Header.Instance {Header.equated = fixed}} <- TypeBinding.prerequisites instancex
          -- What the instance requires its type to be given, it is given.
          for_ fixed $ \(index, typex) -> case drop index arguments of
            argument : _ -> unify context position argument (Substitute.Type.substitute (Strict.Vector.fromList arguments) typex)
            [] -> pure ()
          case dependencies of
            Constraints dependencies -> do
              arguments <- for dependencies $ \constraint@Simple.Constraint.Constraint {classx} ->
                let argument =
                      Substitute.Type.substitute
                        (Strict.Vector.fromList arguments)
                        (Simple.argument constraint)
                 in constrain context position classx argument
              pure Evidence.Variable {variable, instanciation = Instanciation arguments}
            Value {levity} ->
              pure Evidence.Variable {variable, instanciation = Instanciation.Mono {levity = Substitute.Type.logical levity}}
      where
        variable = Evidence.Direct (Type2.Index classx) index
    plainly context@Context {typeEnvironment} classx (Constructor (Type2.Index index)) arguments
      | TypeBinding {dataInstances} <- typeEnvironment Type.Table.! index,
        Just instancex <- Map.lookup classx dataInstances = do
          ForallOver {constraints = dependencies, result = Header.Instance {Header.equated = fixed}} <- TypeBinding.prerequisites instancex
          -- What the instance requires its type to be given, it is given.
          for_ fixed $ \(index, typex) -> case drop index arguments of
            argument : _ -> unify context position argument (Substitute.Type.substitute (Strict.Vector.fromList arguments) typex)
            [] -> pure ()
          case dependencies of
            Constraints dependencies -> do
              arguments <- for dependencies $ \constraint@Simple.Constraint.Constraint {classx} ->
                let argument =
                      Substitute.Type.substitute
                        (Strict.Vector.fromList arguments)
                        (Simple.argument constraint)
                 in constrain context position classx argument
              pure Evidence.Variable {variable, instanciation = Instanciation arguments}
            Value {levity} ->
              pure Evidence.Variable {variable, instanciation = Instanciation.Mono {levity = Substitute.Type.logical levity}}
      where
        variable = Evidence.Direct classx (Type2.Index index)
    plainly context classx (Call function argument) arguments =
      constrainWith context classx function (argument : arguments)
    plainly context classx (Function argument result) arguments = do
      typeCheck context position (Type Small) argument
      typeCheck context position (Type Small) result
      constrainWith context classx (Constructor Type2.Arrow `Call` argument `Call` result) arguments
    plainly context classx typex arguments = case typex of
      Constructor typex -> Builtin.constrain quit constrain classx typex arguments
      _ -> quit
      where
        constrain classx typex = constrainWith context classx typex []
        quit = abort position (Constrain context_ classx_ term_ arguments_)

-- |
-- Whether what a class is required of is something given every type: the
-- last thing it is given is the type that stands for them all.
everywhere :: [Simple.Type scope] -> Bool
everywhere = \case
  [] -> False
  arguments -> case last arguments of
    Constructor Type2.Every -> True
    _ -> False


-- |
-- Take a type that was never worked out to be one of the types its
-- module's @default@ declaration lists, if classes are asked of it, as the
-- Haskell report has it: the first that is an instance of every one of
-- them, if each is asked of the type alone and at least one is a class of
-- numbers. Whether it is now worked out is said.
--
-- The instances are looked up as any other is, so a class of the program's
-- own may be asked of the type too, which the report does not have.
defaulted :: Context s scope -> Position -> Type s scope -> ST s Bool
defaulted context position typex = case typex of
  Logical (Shift logical) -> defaulted (Shift0.unshift context) position (Logical logical)
  Logical (Box reference) ->
    readSTRef reference >>= \case
      Solved typex -> defaulted context position typex
      Skolem {} -> pure False
      Unsolved {constraints} -> do
        let classes = Map.keys constraints
            alone Delay {arguments} = null arguments
            fits candidate = all (\classx -> instanced context classx candidate) classes
        numbers <- isJust <$> firstM (numeric context) classes
        -- What a default declaration lists has to be a number, as the
        -- report has it: that is asked of each, as of any type.
        for_ (defaulting context) $ \candidate ->
          constrain context position Type2.Num (Constructor candidate)
        case find fits (defaulting context) of
          Just candidate
            | numbers && all alone (concat (Map.elems constraints)) -> do
                unify context position typex (Constructor candidate)
                pure True
          _ -> pure False
  _ -> pure True

-- |
-- Whether a class is one of numbers: @Num@, or one that requires it.
numeric :: Context s scope -> Type2.Index scope -> ST s Bool
numeric context@Context {typeEnvironment} classx
  | classx == Type2.Num = pure True
  | otherwise = do
      Class.Class {constraints} <- do
        let get index = assumeClass <$> TypeBinding.content (typeEnvironment Type.Table.! index)
        Core.Builtin.index pure get classx
      let supers = [super | Simple.Constraint.Constraint {classx = super, arguments} <- toList constraints, null arguments]
      isJust <$> firstM (numeric context) supers

-- |
-- Whether a type that is given nothing is an instance of a class, as
-- 'constrainWith' would find it.
instanced :: Context s scope -> Type2.Index scope -> Type2.Index scope -> Bool
instanced Context {typeEnvironment} classx typex = ofClass || ofType || builtin
  where
    ofClass = case classx of
      Type2.Index index
        | TypeBinding {classInstances} <- typeEnvironment Type.Table.! index -> Map.member typex classInstances
      _ -> False
    ofType = case typex of
      Type2.Index index
        | TypeBinding {dataInstances} <- typeEnvironment Type.Table.! index -> Map.member classx dataInstances
      _ -> False
    builtin = isJust (Builtin.constrain Nothing (\_ () -> Nothing) classx typex [])
