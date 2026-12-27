-- |
-- Checking the head of a call: a variable, a constructor, a record selector
-- or a class method, each taken at a fresh instance of its type, which is
-- unified with the type it is used as. 'variable' and 'constructor' are also
-- used by "Semantic.Check.Go.Expression" for heads it checks itself.
module Semantic.Check.Go.CallHead where

import Control.Monad.ST (ST)
import qualified Core.Builtin as Builtin
import qualified Core.Tree.Class as Class
import Core.Tree.Class (EvidenceInfo (..))
import Core.Tree.TypeDeclaration (assumeClass, assumeData)
import qualified Data.Vector.Strict as Strict.Vector
import qualified Semantic.Check.Instanciate.Class as ClassInstance
import qualified Semantic.Check.Instanciate.Constructor as ConstructorInstance
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Linear as Linear
import Data.Foldable (traverse_)
import Semantic.Check.Instanciate.Data (DataInstance (..))
import qualified Semantic.Check.Instanciate.Data as DataInstance
import qualified Semantic.Check.Instanciate.Entry as EntryInstance (takenWith)
import qualified Semantic.Check.Simple.Data as Simple.Data
import qualified Core.Type.Substitute as Type.Substitute (logical)
import Error (schemeParametersBare)
import Semantic.Check.Temporary.ConstructorInfo (ConstructorInfo)
import qualified Semantic.Check.Temporary.ConstructorInfo as ConstructorInfo
import qualified Semantic.Check.Temporary.SelectorInfo as SelectorInfo
import qualified Semantic.Tree.Info.Selector as Solved.SelectorInfo (SelectorInfo (..))
import Semantic.Check.Binding.Term (TermBinding (..), Type (..))
import qualified Semantic.Check.Binding.Type as TypeBinding
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Method as Method
import qualified Semantic.Index.Selector as Selector
import qualified Semantic.Index.Table.Term as Term ((!))
import qualified Semantic.Index.Table.Type as Type
import qualified Semantic.Index.Term as Term (Index)
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.CallHead as Semantic
import qualified Semantic.Tree.CallHead as Solved
import qualified Semantic.Tree.Expression as Solved.Expression (Expression)
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

-- |
-- What a head of a call is once it is solved, given what it is called with,
-- which "Semantic.Check.Go.Expression" checks.
type Given arguments layout s scope =
  Unify.Solve s (arguments (Solved.Expression.Expression layout Check scope) -> Solved.CallHead arguments layout Check scope)

-- |
-- A head that is not given the parameters its scheme names, if it names
-- any: one that names some is refused, as a use without them.
check ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.CallHead given layout' Resolve scope ->
  ST s (Given arguments layout s scope)
check context typex callHead = do
  (given, parameters) <- checkWith context typex callHead
  case parameters of
    [] -> pure given
    _ -> schemeParametersBare (position callHead) (length parameters)
  where
    position = \case
      Semantic.Variable {variablePosition} -> variablePosition
      Semantic.Constructor {constructorPosition} -> constructorPosition
      Semantic.Selector {selectorPosition} -> selectorPosition
      Semantic.Method {methodPosition} -> methodPosition

-- |
-- A head, and the schemes of the parameters its scheme names, which the use
-- gives, as its scheme's context asks (see "Semantic.Check.Parameters"):
-- a variable's or a method's may name some.
checkWith ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.CallHead given layout' Resolve scope ->
  ST s (Given arguments layout s scope, [Unify.Forall s scope])
checkWith context@Context {termEnvironment} typex Semantic.Variable {variablePosition, variable = index} = do
  let TermBinding {typex = binding, counted} = termEnvironment Term.! index
  -- A linear name's use is counted.
  traverse_ (Linear.used context variablePosition) counted
  scheme <-
    binding >>= \case
      Wobbly scheme -> pure scheme
      Rigid scheme -> pure (Type.Substitute.logical scheme)
  (typex', instanciation, parameters) <- Unify.instanciateWith context variablePosition scheme
  typex' <- Linear.weakened context typex'
  Unify.unify context variablePosition typex typex'
  pure (variable context variablePosition index instanciation, parameters)
checkWith context typex callHead@Semantic.Method {} = methodHead context typex callHead
checkWith context typex callHead = do
  given <- plain context typex callHead
  pure (given, [])

plain ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.CallHead given layout' Resolve scope ->
  ST s (Given arguments layout s scope)
plain _ _ Semantic.Variable {} = error "a variable is checked by checkWith"
plain _ _ Semantic.Method {} = error "a method is checked by checkWith"
plain context@Context {typeEnvironment} typex Semantic.Constructor {constructorPosition, constructor = index} =
  do
    let Constructor.Index {typeIndex, constructorIndex} = index
    datax <- do
      let get index = assumeData <$> TypeBinding.content (typeEnvironment Type.! index)
      Builtin.index pure get typeIndex
    DataInstance {constructors} <-
      Simple.Data.instanciate ConstructorInstance.Build context constructorPosition datax
    let instancex = constructors Strict.Vector.! constructorIndex
        base = DataInstance.constructed instancex typeIndex
    -- A constructor is linear in what it holds, and may be used where a
    -- function that is not is wanted.
    typex' <- Linear.weakened context (ConstructorInstance.function instancex base)
    ConstructorInstance.mark context instancex
    Unify.unify context constructorPosition typex typex'
    constructorInfo <- ConstructorInstance.built context instancex
    pure $ constructor context constructorPosition index constructorInfo
plain
  context@Context {typeEnvironment}
  typex
  Semantic.Selector {selectorPosition, selector} = do
    let Selector.Index {typeIndex, selectorIndex} = selector
    datax <- do
      let get index = assumeData <$> TypeBinding.content (typeEnvironment Type.! index)
      Builtin.index pure get typeIndex
    instancex <- Simple.Data.instanciateMark context selectorPosition datax
    Simple.Data.agree context selectorPosition datax instancex selectorIndex
    let selectorInfo = DataInstance.selectorInfo instancex selectorIndex
    (selected, applied) <- EntryInstance.takenWith context selectorPosition (DataInstance.selectorEntry instancex selectorIndex)
    let typex' = DataInstance.selecting instancex typeIndex selectorIndex selected
    Unify.unify context selectorPosition typex typex'
    pure $ do
      selectorInfo <- SelectorInfo.solve context selectorInfo
      -- A field whose scheme requires something is taken with the evidence
      -- for it.
      selectorInfo <- case applied of
        Nothing -> pure selectorInfo
        Just instanciation -> do
          instanciation <- Unify.solveEvidence context selectorPosition instanciation
          pure $ case selectorInfo of
            Solved.SelectorInfo.Uniform {} -> Solved.SelectorInfo.Constrained {instanciation}
            Solved.SelectorInfo.Newtype -> Solved.SelectorInfo.ConstrainedNewtype {instanciation}
            Solved.SelectorInfo.Disjoint {select} -> Solved.SelectorInfo.ConstrainedDisjoint {select, instanciation}
            other -> other
      pure $ \arguments ->
        Solved.Selector
          { selectorPosition,
            selector,
            selectorInfo = Solved selectorInfo,
            arguments
          }
methodHead ::
  Context s scope ->
  Unify.Type s scope ->
  Semantic.CallHead given layout' Resolve scope ->
  ST s (Given arguments layout s scope, [Unify.Forall s scope])
methodHead
  context@Context {typeEnvironment}
  typex
  Semantic.Method {methodPosition, method} = do
    case method of
      Method.Index {typeIndex, methodIndex} -> do
        classx <- do
          let get index = assumeClass <$> TypeBinding.content (typeEnvironment Type.! index)
          Builtin.index pure get typeIndex
        instancex <- ClassInstance.instanciate context methodPosition typeIndex classx
        let function = ClassInstance.methodFunction instancex methodIndex
            methodInfo = ClassInstance.info instancex
            EvidenceInfo evidence = Class.evidence instancex
        (typex', instanciation, parameters) <- Unify.instanciateWith context methodPosition function
        Unify.unify context methodPosition typex typex'
        let given = do
              evidence <- Unify.solveEvidence context methodPosition evidence
              instanciation <- Unify.solveEvidence context methodPosition instanciation
              pure $ \arguments ->
                Solved.Method
                  { methodPosition,
                    method,
                    evidence = Solved evidence,
                    instanciation = Solved instanciation,
                    methodInfo = Solved methodInfo,
                    arguments
                  }
        pure (given, parameters)
methodHead _ _ _ = error "a method is a method"

-- | A variable, used as the type it is given.
variable ::
  Context s scope ->
  Position ->
  Term.Index scope ->
  Unify.Instanciation s scope ->
  Given arguments layout s scope
variable context variablePosition variable instanciation = do
  instanciation <- Unify.solveEvidence context variablePosition instanciation
  pure $ \arguments ->
    Solved.Variable
      { variablePosition,
        variable,
        instanciation = Solved instanciation,
        arguments
      }

-- | A constructor, made into what it makes.
constructor ::
  Context s scope ->
  Position ->
  Constructor.Index scope ->
  ConstructorInfo s scope ->
  Given arguments layout s scope
constructor context constructorPosition constructor constructorInfo = do
  constructorInfo <- ConstructorInfo.solve context constructorInfo
  pure $ \arguments ->
    Solved.Constructor
      { constructorPosition,
        constructor,
        constructorInfo = Solved constructorInfo,
        arguments
      }
