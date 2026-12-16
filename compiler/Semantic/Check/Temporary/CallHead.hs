module Semantic.Check.Temporary.CallHead where

import Control.Monad.ST (ST)
import qualified Core.Builtin as Builtin
import Core.Tree.Class (EvidenceInfo (..))
import qualified Core.Tree.Class as Class
import Core.Tree.Data (TypesInfo (..))
import qualified Core.Tree.Data as Data
import Core.Tree.Type ((#), (-#>))
import qualified Core.Tree.Type as Core
import Core.Tree.TypeDeclaration (assumeClass, assumeData)
import Data.Traversable (mapAccumM)
import qualified Data.Vector.Strict as Strict.Vector
import Semantic.Check.Binding.Term (TermBinding (..), Type (..))
import qualified Semantic.Check.Binding.Type as TypeBinding
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Instanciate.Class as ClassInstance
import qualified Semantic.Check.Instanciate.Constructor as ConstructorInstance
import qualified Semantic.Check.Instanciate.Data as DataInstance
import Semantic.Check.Scheme (instanciate)
import Semantic.Check.Temporary.ConstructorInfo (ConstructorInfo)
import qualified Semantic.Check.Temporary.ConstructorInfo as ConstructorInfo
import {-# SOURCE #-} Semantic.Check.Temporary.Expression (Expression)
import {-# SOURCE #-} qualified Semantic.Check.Temporary.Expression as Expression
import Semantic.Check.Temporary.SelectorInfo (SelectorInfo)
import qualified Semantic.Check.Temporary.SelectorInfo as SelectorInfo
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Method as Method
import qualified Semantic.Index.Selector as Selector
import qualified Semantic.Index.Table.Term as Term ((!))
import qualified Semantic.Index.Table.Type as Type
import qualified Semantic.Index.Term as Term (Index)
import Semantic.Layout (Group)
import Semantic.Stage (Check, Resolve)
import qualified Semantic.Tree.CallHead as Semantic
import qualified Semantic.Tree.CallHead as Solved
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import Semantic.Tree.Info.Method (MethodInfo)
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

data CallHead arguments s scope
  = Variable
      { variablePosition :: !Position,
        variable :: !(Term.Index scope),
        instanciation :: !(Unify.Instanciation s scope),
        arguments :: !(arguments (Expression s scope))
      }
  | Constructor
      { constructorPosition :: !Position,
        constructor :: !(Constructor.Index scope),
        constructorInfo :: !(ConstructorInfo s scope),
        arguments :: !(arguments (Expression s scope))
      }
  | Selector
      { selectorPosition :: !Position,
        selector :: !(Selector.Index scope),
        selectorInfo :: !(SelectorInfo s scope),
        arguments :: !(arguments (Expression s scope))
      }
  | Method
      { methodPosition :: !Position,
        method :: !(Method.Index scope),
        evidence :: !(Unify.Evidence s scope),
        instanciation :: !(Unify.Instanciation s scope),
        methodInfo :: !(MethodInfo scope),
        arguments :: !(arguments (Expression s scope))
      }

check ::
  (Traversable arguments) =>
  Context s scope ->
  Unify.Type s scope ->
  Semantic.CallHead arguments Group Resolve scope ->
  ST s (CallHead arguments s scope)
check context@Context {termEnvironment, typeEnvironment} typex callHead = do
  arguments <- pure $ Solved.arguments callHead
  types <- sequence $ Strict.Vector.replicate (length arguments) $ Unify.fresh Core.typex
  let function = foldr (-#>) typex types
      checkArgument n argument = do
        argument <- Expression.check context (types Strict.Vector.! n) argument
        pure (n + 1, argument)
  (_, arguments) <- mapAccumM checkArgument (0 :: Int) arguments
  typex <- pure function
  case callHead of
    Semantic.Variable {variablePosition, variable} -> do
      let TermBinding binding = termEnvironment Term.! variable
      binding >>= \case
        Wobbly scheme -> do
          (typex', instanciation) <- Unify.instanciate context variablePosition scheme
          Unify.unify context variablePosition typex typex'
          pure Variable {variablePosition, variable, instanciation, arguments}
        Rigid scheme -> do
          (typex', instanciation) <- instanciate context variablePosition scheme
          Unify.unify context variablePosition typex typex'
          pure Variable {variablePosition, variable, instanciation, arguments}
    Semantic.Constructor {constructorPosition, constructor} -> do
      let Constructor.Index typeIndex constructorIndex = constructor
      datax <- do
        let get index = assumeData <$> TypeBinding.content (typeEnvironment Type.! index)
        Builtin.index pure get typeIndex
      Data.Definition {types, constructors} <-
        DataInstance.instanciate context constructorPosition datax
      let root = Core.constructor typeIndex
          base = foldl (#) root $ case types of
            TypesInfo types -> types
          instancex = constructors Strict.Vector.! constructorIndex
          typex' = ConstructorInstance.function instancex base
          constructorInfo = ConstructorInstance.info instancex
      ConstructorInstance.mark context instancex
      Unify.unify context constructorPosition typex typex'
      pure Constructor {constructorPosition, constructor, constructorInfo, arguments}
    Semantic.Selector {selectorPosition, selector} -> do
      let Selector.Index typeIndex selectorIndex = selector
      datax <- do
        let get index = assumeData <$> TypeBinding.content (typeEnvironment Type.! index)
        Builtin.index pure get typeIndex
      instancex <- DataInstance.instanciateMark context selectorPosition datax
      let selectorInfo = DataInstance.selectorInfo instancex selectorIndex
          typex' = DataInstance.selectorFunction instancex selector
      Unify.unify context selectorPosition typex typex'
      pure Selector {selectorPosition, selector, selectorInfo, arguments}
    Semantic.Method {methodPosition, method} -> do
      case method of
        Method.Index typeIndex methodIndex -> do
          classx <- do
            let get index = assumeClass <$> TypeBinding.content (typeEnvironment Type.! index)
            Builtin.index pure get typeIndex
          instancex <- ClassInstance.instanciate context methodPosition typeIndex classx
          let function = ClassInstance.methodFunction instancex methodIndex
              methodInfo = ClassInstance.info instancex
              EvidenceInfo evidence = Class.evidence instancex
          (typex', instanciation) <- Unify.instanciate context methodPosition function
          Unify.unify context methodPosition typex typex'
          pure Method {methodPosition, method, evidence, instanciation, methodInfo, arguments}

solve ::
  (Traversable arguments) =>
  CallHead arguments s scope ->
  Unify.Solve s (Solved.CallHead arguments Group Check scope)
solve = \case
  Variable {variablePosition, variable, instanciation, arguments} -> do
    instanciation <- Unify.solveEvidence variablePosition instanciation
    arguments <- traverse Expression.solve arguments
    pure
      Solved.Variable
        { variablePosition,
          variable,
          instanciation = Solved instanciation,
          arguments
        }
  Constructor {constructorPosition, constructor, constructorInfo, arguments} -> do
    constructorInfo <- ConstructorInfo.solve constructorInfo
    arguments <- traverse Expression.solve arguments
    pure $
      Solved.Constructor
        { constructorPosition,
          constructor,
          constructorInfo = Solved constructorInfo,
          arguments
        }
  Selector {selectorPosition, selector, selectorInfo, arguments} -> do
    selectorInfo <- SelectorInfo.solve selectorInfo
    arguments <- traverse Expression.solve arguments
    pure $
      Solved.Selector
        { selectorPosition,
          selector,
          selectorInfo = Solved selectorInfo,
          arguments
        }
  Method {methodPosition, method, evidence, instanciation, methodInfo, arguments} -> do
    evidence <- Unify.solveEvidence methodPosition evidence
    instanciation <- Unify.solveEvidence methodPosition instanciation
    arguments <- traverse Expression.solve arguments
    pure $
      Solved.Method
        { methodPosition,
          method,
          evidence = Solved evidence,
          instanciation = Solved instanciation,
          methodInfo = Solved methodInfo,
          arguments
        }
