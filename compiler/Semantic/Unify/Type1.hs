-- | This module exists purely to work around `.hs-boot` module limitations.
-- Here, `constrain` returns evidence so it would make the `.hs-boot` modules
-- of `Semantic.Unify.Type` and `Semantic.Unify.Evidence` mutually recursive,
-- which GHC doesn't allow.
module Semantic.Unify.Type1 where

import Control.Monad.ST (ST)
import qualified Core.Evidence.Substitute as Evidence.Substitute
import qualified Core.Tree.Constraint as Simple.Constraint
import qualified Core.Tree.Evidence as Evidence (EvidenceF (..))
import qualified Core.Tree.Forall as Header (Instance (..))
import Core.Tree.Instanciation (StrategyF (..))
import qualified Core.Tree.Instanciation as Instanciation (InstanciationF (..))
import Core.Tree.Type (TypeF (..), (#))
import qualified Core.Tree.Type as Type
import qualified Core.Type.Substitute as Substitute.Type
import qualified Core.Type.Substitute as Type.Substitute
import Data.Foldable (toList, traverse_)
import qualified Data.Map as Map
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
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
import Semantic.Unify.Region (Outer (..), Simplified (..), equivalent, lower, regional, simplified)
import Semantic.Scope (Environment (..))
import qualified Semantic.Unify.Builtin as Builtin (constrain)
import {-# SOURCE #-} Semantic.Unify.Error (Error (..), abort)
import Semantic.Unify.Evidence (Evidence)
import qualified Semantic.Unify.Evidence as Evidence (Box (..), Logical (..))
import {-# SOURCE #-} Semantic.Unify.Forall (instanciate)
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
import Data.Maybe (isJust, isNothing)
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
    constrainWith context classx term arguments = do
      let whole = foldl (#) term arguments
      region <- regional whole
      if region
        then regionally context classx whole
        else ordinary context classx term arguments
    ordinary ::
      forall scope.
      Context s scope ->
      Type2.Index scope ->
      Type s scope ->
      [Type s scope] ->
      ST s (Evidence s scope)
    ordinary context classx term arguments = do
      let whole = foldl (#) term arguments
      given <- firstM (\(subject, _) -> compared False subject whole) (givens context classx)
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
    -- What a match that this is inside says holds, holds. So does what is
    -- known of a type variable that a match says is a type: what was
    -- required of the variable is had of the type.
    givens :: forall scope. Context s scope -> Type2.Index scope -> [(Type s scope, Evidence s scope)]
    givens Context {equalities, localEnvironment} classx = known ++ told
      where
        known = [(subject, evidence) | Local.Given classx' subject evidence <- equalities, classx' == classx]
        told =
          [ (foldl (#) typex (Substitute.Type.logical <$> toList arguments'), Evidence.Substitute.logical evidence)
          | Local.Equality index typex <- equalities,
            Local.Rigid {constraints} <- [localEnvironment Local.Table.! index],
            Just candidates <- [Map.lookup classx constraints],
            Local.Constraint {arguments = arguments', evidence} <- candidates
          ]
    -- A class asked of a region made with the operators of regions, or of
    -- the empty region or the whole one (or of such a multiplicity). Two
    -- regions that are the same whatever their atoms are, are the same
    -- region, so what is had of one is had of the other: the region is
    -- taken as plainly as it can be written. If that is the empty region or
    -- the whole one, the instance for it is looked up; if it is one atom,
    -- the class is asked of that atom. An instance can only be for one of
    -- the two constants, or for another type, never for a region made with
    -- the operators (see "Semantic.Resolve.Temporary.Complete.ClassInstance"),
    -- so no two instances can be for the same region, and which is used
    -- does not depend on how the region is written. A region that is made
    -- of more than that is had only if what is given here says so; while
    -- it has unknowns in it, it is asked again once one of them is worked
    -- out, so what is found does not depend on the order in which things
    -- are worked out. One whose unknowns are never worked out is ambiguous.
    regionally ::
      forall scope.
      Context s scope ->
      Type2.Index scope ->
      Type s scope ->
      ST s (Evidence s scope)
    regionally context classx whole = do
      given <- firstM (\(subject, _) -> equivalent subject whole) (givens context classx)
      case given of
        Just (_, evidence) -> pure evidence
        Nothing -> do
          Simplified {simplest, compound, unworked, beyond} <- simplified whole
          if not compound
            then ordinary context classx simplest []
            else case unworked of
              reference : _ -> waiting context classx simplest reference
              [] -> case beyond of
                Just (Outer _) ->
                  lower simplest >>= \case
                    Just outside -> outward context classx outside
                    Nothing -> abort position (Constrain context classx simplest [])
                Nothing -> abort position (Constrain context classx simplest [])
    -- A class asked of a region with only unknowns of a scope further out in
    -- it is asked there.
    outward ::
      forall scope scopes.
      Context s (scope ':+ scopes) ->
      Type2.Index (scope ':+ scopes) ->
      Type s scopes ->
      ST s (Evidence s (scope ':+ scopes))
    outward context classx outside = do
      let quit = abort position $ Unshift context (Constructor classx)
      classx <- Type2.partialUnshift quit classx
      Evidence.Substitute.shift Shift0.Shift <$> constrainWith (Shift0.unshift context) classx outside []
    -- The class waits on an unknown of the region, and is asked of the
    -- region again once the unknown is worked out.
    waiting ::
      forall scope.
      Context s scope ->
      Type2.Index scope ->
      Type s scope ->
      STRef s (Box s scope) ->
      ST s (Evidence s scope)
    waiting context classx region reference = do
      universe <- fresh Universe
      target <- fresh (Type universe)
      real <- Context.lookupKind position context classx
      unify context position (Function Type.many target Constraint) real
      typeCheck context position target region
      logical <- newSTRef Evidence.Unsolved {subject = Just region}
      let evidence = Evidence.Logical (Evidence.Box logical)
          delay = Delay {arguments = [], evidence, ofRegion = Just region}
      readSTRef reference >>= \case
        Unsolved {kind, constraints, erasure} ->
          writeSTRef reference $! Unsolved {kind, constraints = Map.insertWith (flip (++)) classx [delay] constraints, erasure}
        _ -> error "a region waits on an unknown that is worked out"
      pure evidence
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
              unify context position (Function Type.many target Constraint) real

              typeCheck context position target (foldl (#) term arguments)
              logical <- newSTRef Evidence.Unsolved {subject = Just term}
              let delay = Delay {arguments, evidence = Evidence.Logical (Evidence.Box logical), ofRegion = Nothing}
              writeSTRef reference $! Unsolved {kind, constraints = Map.insert classx [delay] constraints, erasure}
              pure $ Evidence.Logical (Evidence.Box logical)
            -- The class is asked of the variable already. If it is asked
            -- of it given these same arguments, this is the same question.
            -- Otherwise it is one more.
            Just delays -> do
              found <- firstM (\Delay {arguments = arguments', ofRegion} -> (isNothing ofRegion &&) <$> sameAll arguments arguments') delays
              case found of
                Just Delay {evidence} -> pure evidence
                Nothing -> do
                  logical <- newSTRef Evidence.Unsolved {subject = Just term}
                  let delay = Delay {arguments, evidence = Evidence.Logical (Evidence.Box logical), ofRegion = Nothing}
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
          scheme <- TypeBinding.prerequisites instancex
          -- What the instance requires to be the same, such as what its type
          -- is given, is made the same as it is instanciated.
          (Header.Instance {types}, instanciation) <- instanciate context position (Type.Substitute.logical scheme)
          sequence_ $ zipWith (unify context position) (toList types) arguments
          pure Evidence.Variable {variable, instanciation}
      where
        variable = Evidence.Direct (Type2.Index classx) index
    plainly context@Context {typeEnvironment} classx (Constructor (Type2.Index index)) arguments
      | TypeBinding {dataInstances} <- typeEnvironment Type.Table.! index,
        Just instancex <- Map.lookup classx dataInstances = do
          scheme <- TypeBinding.prerequisites instancex
          -- What the instance requires to be the same, such as what its type
          -- is given, is made the same as it is instanciated.
          (Header.Instance {types}, instanciation) <- instanciate context position (Type.Substitute.logical scheme)
          sequence_ $ zipWith (unify context position) (toList types) arguments
          pure Evidence.Variable {variable, instanciation}
      where
        variable = Evidence.Direct classx (Type2.Index index)
    plainly context classx (Call function argument) arguments =
      constrainWith context classx function (argument : arguments)
    -- An instance for functions is one for plain functions, @(->) a b@.
    plainly context classx (Function multiplicity argument result) arguments = do
      unify context position Type.many multiplicity
      typeCheck context position Type.typex argument
      typeCheck context position Type.typex result
      constrainWith context classx (Constructor Type2.Arrow `Call` argument `Call` result) arguments
    plainly context classx typex arguments = case typex of
      Constructor typex -> do
        instanciation <- Builtin.constrain quit doneSingle doneCall constrain classx typex arguments
        pure Evidence.Variable {variable = Evidence.Direct classx typex, instanciation}
      _ -> quit
      where
        doneSingle = Strict.Vector.fromList arguments Instanciation.::<> Mono {levity = Type.lazy}
        doneCall parameters = Strict.Vector.fromList arguments Instanciation.::<> strategy
          where
            strategy = Instanciation $ Strict.Vector.fromList parameters
        constrain classx typex = constrainWith context classx typex []
        quit :: ST s x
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
      Unsolved {constraints}
        -- A class asked of a region that this unknown is part of, that is
        -- still not worked out: no instance can be chosen for it.
        | (classx, region) : _ <- [(classx, region) | (classx, delays) <- Map.toList constraints, Delay {ofRegion = Just region} <- delays] ->
            abort position (Constrain context classx region [])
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
    builtin = isJust (Builtin.constrain Nothing () (const ()) (\_ () -> Nothing) classx typex [])
