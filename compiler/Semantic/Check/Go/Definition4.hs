{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- Checking the definition of a term as cells of the table of declarations.
-- One with a type signature is checked against it, and a foreign call's
-- marshalling is worked out from it. Ones without are checked as a group,
-- with the others they use and are used by, whose types are worked out
-- together and generalized; a 'Link' is one whose group another declaration
-- holds. 'Solve' says whether what is checked is solved at once ('now', for
-- a module's declarations) or with what it is inside ('delay', for local
-- ones).
module Semantic.Check.Go.Definition4 where

import Control.Monad.ST (ST)
import Data.Foldable (toList)
import Data.STRef (modifySTRef, newSTRef, readSTRef, writeSTRef)
import qualified Core.Foreign as Foreign
import qualified Core.Tree.Constraints as Simple.Constraints (simplify)
import qualified Semantic.Check.Parameters as Parameters
import Core.Tree.Forall (ForallOver (..))
import qualified Core.Tree.Forall as Forall (Map (..), map, simplify)
import qualified Core.Tree.Type as Core
import qualified Core.Tree.Type as Simple (simplify)
import qualified Core.Tree.TypeLambda as Simple (TypeLambdaOver (..))
import qualified Core.Type.Substitute as Substitute.Type
import Data.Functor.Identity (Identity (..))
import qualified Data.Vector as Vector
import qualified Data.Vector.Strict as Strict.Vector
import Data.Void (Void)
import Core.Representation (Representation (Boxed))
import qualified Core.Representation as Representation (known, strictly)
import Core.Tree.Constraints (ConstraintsF (..))
import Error (cyclicalTypeChecking, lazyUnboxed, strictValueForm, varyingRepresentation)
import qualified Graph.Topological as Topological
import qualified Core.Builtin as Builtin
import Core.Tree.TypeDeclaration (assumeData)
import Semantic.Check.Context (Context (..), groupTermBindings, postponed)
import qualified Semantic.Check.Binding.Type as TypeBinding
import qualified Semantic.Index.Table.Type as Table.Type
import qualified Semantic.Check.Mask as Mask
import Semantic.Check.Monomorphic (Monomorphic (..))
import qualified Semantic.Check.ValueForm as ValueForm
import qualified Semantic.Check.Representation as Known (known)
import qualified Semantic.Check.Scheme as Solved.Scheme
import qualified Semantic.Check.Go.Definition3 as Definition3
import qualified Semantic.Check.Temporary.Scheme as Scheme
import qualified Semantic.Layout as Layout
import Semantic.Scope (Environment (..), Local)
import Semantic.Shift (Category (Shift))
import qualified Semantic.Shift as Shift
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.Combinators.Implicit as Implicit
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import qualified Semantic.Tree.Definition2 as Definition2 (Definition2 (..), ForeignCall (..))
import qualified Semantic.Tree.Definition3 as Tree.Definition3 (Definition3 (..))
import qualified Semantic.Tree.Constraints as Constraints
import Semantic.Tree.Definition4 (Annotation (..), Definition4 (..))
import Semantic.Tree.Group (Element (..), Group (..), Set (..), Types (..))
import Semantic.Tree.Scheme as Solved (Scheme (..))
import qualified Semantic.Tree.TypePattern as TypePattern
import Semantic.Unify (SolveType)
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

checkAnnotation ::
  -- | Whether what is checked is given a name, so that it has to be known how
  -- it is kept.
  Bool ->
  Context s scope ->
  Solved.Scheme Position Check scope ->
  -- | Check what has the scheme, given how many parameters the scheme names
  -- and the type to check it against: what is given for them, or, if it
  -- names some, the function they would make with it (see
  -- "Semantic.Check.Parameters").
  ( Context s (Local ':+ scope) ->
    Int ->
    Unify.Type s (Local ':+ scope) ->
    ST s (Unify.Solve s (typex (Local ':+ scope)))
  ) ->
  ST s (Unify.Solve s (Simple.TypeLambdaOver typex scope))
checkAnnotation
  bound
  context
  Solved.Scheme
    { startPosition,
      parameters,
      constraints,
      result
    }
  go =
    do
      let typex = Substitute.Type.logical $ Simple.simplify result
          named = Parameters.named (Simple.Constraints.simplify constraints)
      -- What the signature says is said where it is written.
      context <- Solved.Scheme.augmentNominal startPosition parameters constraints Mask.Runtime context
      representation <- Known.known context startPosition typex
      definition <- go context (length named) (Parameters.curried (Substitute.Type.logical <$> named) typex)
      pure $ do
        definition <- definition
        kept <- case constraints of
          -- What requires something is a function of the evidence for it.
          Constraints.Constraints {} -> pure (Simple.Constraints.simplify constraints)
          _ | not bound -> pure (Simple.Constraints.simplify constraints)
          Constraints.Lazy -> do
            representation <- representation
            case representation of
              Boxed -> pure (Simple.Constraints.simplify constraints)
              _ -> lazyUnboxed startPosition
          _ -> do
            representation <- representation
            -- What is not boxed is always evaluated, and Core is told how it
            -- is kept.
            pure $ case representation of
              Boxed -> Simple.Constraints.simplify constraints
              _ -> Value {levity = Representation.strictly representation}
        pure
          Simple.TypeLambdaOver
            { parameters = TypePattern.typex' <$> parameters,
              constraints = kept,
              result = definition
            }

data Solve solve logical s scope = Solve
  { solve :: forall a. Unify.Solve s a -> ST s (solve a),
    logical ::
      forall typef.
      (SolveType typef) =>
      Context s scope ->
      Position ->
      typef (Unify.Logical s scope) scope ->
      ST s (typef logical scope),
    -- | What is solved, where it is solved at once, as a module's
    -- declarations are. A strict one has to be a value form.
    solved :: Maybe (Run solve),
    -- | What the declarations at the top of a module share (see
    -- "Semantic.Check.Monomorphic").
    monomorphic :: Maybe (Monomorphic s scope)
  }

-- |
-- How to get what is solved at once.
newtype Run solve = Run (forall a. solve a -> a)

delay :: Solve (Unify.Solve s) (Unify.Logical s scope) s scope
delay =
  Solve
    { solve = pure,
      logical = \_ _ -> pure,
      solved = Nothing,
      monomorphic = Nothing
    }

now :: Solve Identity Void s scope
now =
  Solve
    { solve = fmap Identity . Unify.runSolve,
      logical = \context position -> Unify.runSolve . Unify.solve context position,
      solved = Just (Run runIdentity),
      monomorphic = Nothing
    }

check ::
  (Functor solve) =>
  -- | The place of the declaration among the declarations it is with.
  Int ->
  Position ->
  Solve solve logical s scope ->
  (declarations (ST s) -> Definition4 solve' logical locality (ST s) Layout.Group Check scope) ->
  (declarations (ST s) -> Context s scope) ->
  Definition4 Identity Void locality Identity Layout.Group Resolve scope ->
  Definition4 solve logical locality (Topological.Formula declarations s) Layout.Group Check scope
check declaration position Solve {solve, logical, solved, monomorphic} reflection information = \case
  Annotated (Identity scheme) ::: body ->
    Annotated
      Topological.Formula
        { cycle = cyclicalTypeChecking position,
          run = \declarations -> do
            let context = information declarations
            scheme <- Scheme.check context scheme
            scheme <- Unify.runSolve $ Scheme.solve context scheme
            pure scheme
        }
      ::: Topological.Formula
        { cycle = cyclicalTypeChecking position,
          run = \declarations -> checkingWith monomorphic declaration $ do
            let context = information declarations
                self = reflection declarations
            case self of
              Annotated annotation ::: _ -> do
                scheme <- annotation
                let strict = case scheme of
                      Scheme {constraints} -> case constraints of
                        Constraints.Constraints {} -> False
                        Constraints.Lazy -> False
                        _ -> True
                -- What a function of C is given and gives has to be what C
                -- has, which is known from its type, and from the
                -- definitions of the newtypes in it.
                definition <- case definition of
                  Tree.Definition3.Label info (Definition2.Foreign call@Definition2.ForeignCall {foreignPosition, target, symbol}) -> do
                    let Context {typeEnvironment} = context
                        content index = assumeData <$> TypeBinding.content (typeEnvironment Table.Type.! index)
                    marshalled <- Foreign.callThrough (Builtin.index pure content) foreignPosition target symbol (Forall.simplify scheme)
                    marshalled `seq` pure (Tree.Definition3.Label info (Definition2.Foreign call {Definition2.marshalled = Just marshalled}))
                  Tree.Definition3.Label info (Definition2.Exported call@Definition2.ForeignCall {foreignPosition, target, symbol} exported) -> do
                    let Context {typeEnvironment} = context
                        content index = assumeData <$> TypeBinding.content (typeEnvironment Table.Type.! index)
                    marshalled <- Foreign.callThrough (Builtin.index pure content) foreignPosition target symbol (Forall.simplify scheme)
                    marshalled `seq` pure (Tree.Definition3.Label info (Definition2.Exported call {Definition2.marshalled = Just marshalled} exported))
                  _ -> pure definition
                definition <- checkAnnotation True context scheme $ \context count typex ->
                  Definition3.checkManual position context count typex definition
                definition <- solve definition
                case solved of
                  Just (Run run)
                    | strict,
                      not (ValueForm.definition (Simple.result (run definition))) ->
                        strictValueForm position
                  _ -> pure ()
                pure $ Implicit.Check <$> definition
              _ -> error "bad self annotation"
        }
    where
      Identity (Identity (Implicit.Resolve definition)) = body
  Link link id -> Link link id
  Group group ->
    Group
      Topological.Formula
        { cycle = cyclicalTypeChecking position,
          run = \declarations -> checkingWith monomorphic declaration $ do
            let context = information declarations
            -- A definition's type requires what the definition requires, as
            -- the Haskell report has it, if every definition here is of a
            -- function. A definition that is not is of one type, so that
            -- it is worked out once. With NoConstrainedGeneralisation, a
            -- function is of one type too: what it requires is worked out
            -- by how it is used, or defaulted.
            --
            -- A definition that uses itself, or another that is defined
            -- with it, is such a use of one type, and is given the evidence
            -- the definitions were given when they are taken apart again
            -- (see 'Shift.grouped').
            recursive <- newSTRef False
            let functions = all (\Element {element} -> Definition3.functional element) set
                Context {generalising} = context
                requiring = pure (functions && generalising)
            -- A definition that takes apart a value of an indexed type, and
            -- is no function, is put off until what it is inside has been
            -- checked: by then how it is used has said what type it is, and
            -- it is checked against that. It is of that one type.
            waiting <- case (toList set, postponed context) of
              ([Element {element}], Just waiting) -> do
                indexed <- Definition3.indexed context element
                pure $ if indexed then Just waiting else Nothing
              _ -> pure Nothing
            types Unify.::: set <- Unify.generalizeBody position context requiring (null waiting) $ Unify.Generalize $ \context -> do
              representations <- Vector.replicateM (length set) $ Unify.fresh Core.representation
              fresh <- traverse (Unify.fresh . Core.represented) representations
              let checked = flip Strict.Vector.imapM set $ \index Element {element, link} -> do
                    let element' = Shift.map (Shift.Over Shift) element
                        typex = fresh Vector.! index
                        used = writeSTRef recursive True
                    element <- Definition3.checkAuto position (groupTermBindings used fresh context) (Substitute.Type.shift typex) element'
                    pure $ do
                      element <- element
                      -- A definition here is lazy, so none may be of an
                      -- unboxed type, which is always evaluated: one is made
                      -- strict by giving it a type with a !.
                      representation <- Unify.solve context position (representations Vector.! index)
                      pure $ case Representation.known representation of
                        Just Boxed -> Element {element, link}
                        Just _ -> lazyUnboxed position
                        Nothing -> varyingRepresentation position
                  types = Types (Strict.Vector.fromLazy fresh)
              case waiting of
                Nothing -> do
                  set <- checked
                  pure $ types Unify.::: (Set <$> sequence set)
                Just waiting -> do
                  cell <- newSTRef Nothing
                  modifySTRef waiting (++ [checked >>= writeSTRef cell . Just])
                  let solved =
                        Unify.later (readSTRef cell) >>= \case
                          Just set -> Set <$> sequence set
                          Nothing -> error "a definition that was put off was never checked"
                  pure $ types Unify.::: solved
            -- While they are solved, the definitions of the module see
            -- the types they are being solved at.
            let ForallOver {result = Types each} = types
                members = [Forall.map (Forall.Map (\(Types types) -> types Strict.Vector.! place)) types | place <- [0 .. length each - 1]]
                shown = case monomorphic of
                  Just Monomorphic {solving} -> solving declaration members
                  Nothing -> id
            (set, types) <- shown $ do
              set <- solve set
              types <- logical context position types
              pure (set, types)
            pure $ Solved types :::: (Implicit.Check <$> set)
        }
    where
      Identity (_ :::: Identity (Implicit.Resolve (Set set))) = group

-- |
-- Check a definition, marked as being checked where it is at the top of a
-- module.
checkingWith :: Maybe (Monomorphic s scope) -> Int -> ST s a -> ST s a
checkingWith monomorphic index = case monomorphic of
  Just Monomorphic {checking} -> checking index
  Nothing -> id

solveDefinition ::
  Context s scope ->
  Position ->
  Definition4 (Unify.Solve s) (Unify.Logical s scope) locality Identity Layout.Group Check scope ->
  Unify.Solve s (Definition4 Identity Void locality Identity Layout.Group Check scope)
solveDefinition context position = \case
  (annotation ::: Identity definition) -> do
    definition <- definition
    pure $ annotation ::: Identity (Identity definition)
  Link link id -> pure (Link link id)
  Group (Identity (Solved types :::: set)) -> do
    types <- Unify.solve context position types
    set <- set
    pure $ Group $ Identity (Solved types :::: pure set)
