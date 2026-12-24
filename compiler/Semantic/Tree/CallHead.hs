{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What is called at the head of an application: a variable, a constructor,
-- a field selector or a class method, by its index. Checking fills in what
-- it found for it, such as how a variable's type is instantiated, or the
-- evidence a method is used with.
module Semantic.Tree.CallHead where

import qualified Core.Tree.Evidence as Simple (Evidence)
import qualified Core.Tree.Evidence as Evidence (EvidenceF (Variable, instanciation, variable))
import qualified Core.Tree.Instanciation as Instanciation (InstanciationF ((::<>)), StrategyF (Instanciation, Mono, levity))
import qualified Core.Tree.Instanciation as Simple (Instanciation)
import qualified Core.Tree.Type as Core.Type (strict)
import qualified Data.Vector.Strict as Strict.Vector (empty, fromList)
import qualified Semantic.Index.Evidence as Evidence (Index (Index))
import Data.Functor.Classes (Show1, showsPrec1)
import Data.Kind (Type)
import Semantic.Tree.Info.Constructor (ConstructorInfo)
import Semantic.Tree.Info.Method (MethodInfo)
import Semantic.Tree.Info.Selector (SelectorInfo)
import Semantic.Connect (Connect (..))
import Semantic.FreeVariables (FreeTermVariables (..))
import qualified Semantic.FreeVariables as FreeVariables
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Method as Method
import qualified Semantic.Index.Selector as Selector
import qualified Semantic.Index.Term as Term
import Semantic.Layout (Layout)
import Semantic.Scope (Environment)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Stage)
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import {-# SOURCE #-} Semantic.Tree.Expression (Expression)
import Syntax.Position (Position)

type CallHead :: (Type -> Type) -> Layout -> Stage -> Environment -> Type
data CallHead arguments layout stage scope
  = Variable
      { variablePosition :: !Position,
        variable :: !(Term.Index scope),
        instanciation :: !(Inferred Simple.Instanciation stage scope),
        arguments :: !(arguments (Expression layout stage scope))
      }
  | Constructor
      { constructorPosition :: !Position,
        constructor :: !(Constructor.Index scope),
        constructorInfo :: !(Inferred ConstructorInfo stage scope),
        arguments :: !(arguments (Expression layout stage scope))
      }
  | Selector
      { selectorPosition :: !Position,
        selector :: !(Selector.Index scope),
        selectorInfo :: !(Inferred SelectorInfo stage scope),
        arguments :: !(arguments (Expression layout stage scope))
      }
  | Method
      { methodPosition :: !Position,
        method :: !(Method.Index scope),
        evidence :: !(Inferred Simple.Evidence stage scope),
        instanciation :: !(Inferred Simple.Instanciation stage scope),
        methodInfo :: !(Inferred MethodInfo stage scope),
        arguments :: !(arguments (Expression layout stage scope))
      }

instance (Show1 arguments) => Show (CallHead arguments layout stage scope) where
  showsPrec _ = \case
    Variable {variablePosition, variable, instanciation, arguments} ->
      showString "Variable { "
        . showString "variablePosition = "
        . showsPrec 0 variablePosition
        . showString ", "
        . showString "variable = "
        . showsPrec 0 variable
        . showString ", "
        . showString "instanciation = "
        . showsPrec 0 instanciation
        . showString ", "
        . showString "arguments = "
        . Data.Functor.Classes.showsPrec1 0 arguments
        . showString " }"
    Constructor {constructorPosition, constructor, constructorInfo, arguments} ->
      showString "Constructor { "
        . showString "constructorPosition = "
        . showsPrec 0 constructorPosition
        . showString ", "
        . showString "constructor = "
        . showsPrec 0 constructor
        . showString ", "
        . showString "constructorInfo = "
        . showsPrec 0 constructorInfo
        . showString ", "
        . showString "arguments = "
        . Data.Functor.Classes.showsPrec1 0 arguments
        . showString " }"
    Selector {selectorPosition, selector, selectorInfo, arguments} ->
      showString "Selector { "
        . showString "selectorPosition = "
        . showsPrec 0 selectorPosition
        . showString ", "
        . showString "selector = "
        . showsPrec 0 selector
        . showString ", "
        . showString "selectorInfo = "
        . showsPrec 0 selectorInfo
        . showString ", "
        . showString "arguments = "
        . Data.Functor.Classes.showsPrec1 0 arguments
        . showString " }"
    Method {methodPosition, method, evidence, instanciation, methodInfo, arguments} ->
      showString "Method { "
        . showString "methodPosition = "
        . showsPrec 0 methodPosition
        . showString ", "
        . showString "method = "
        . showsPrec 0 method
        . showString ", "
        . showString "evidence = "
        . showsPrec 0 evidence
        . showString ", "
        . showString "instanciation = "
        . showsPrec 0 instanciation
        . showString ", "
        . showString "methodInfo = "
        . showsPrec 0 methodInfo
        . showString ", "
        . showString "arguments = "
        . Data.Functor.Classes.showsPrec1 0 arguments
        . showString " }"

instance (Functor arguments) => Shift0.Functor (CallHead arguments layout stage) where
  map = Shift.mapDefault

instance (Functor arguments) => Shift.Functor (CallHead arguments layout stage) where
  map category = \case
    Variable {variablePosition, variable, instanciation, arguments} ->
      Variable
        { variablePosition,
          variable = Shift.map category variable,
          instanciation = given category variable instanciation,
          arguments = Shift.map category <$> arguments
        }
    Constructor {constructorPosition, constructor, constructorInfo, arguments} ->
      Constructor
        { constructorPosition,
          constructor = Shift.map category constructor,
          constructorInfo = Shift.map category constructorInfo,
          arguments = Shift.map category <$> arguments
        }
    Selector {selectorPosition, selector, selectorInfo, arguments} ->
      Selector
        { selectorPosition,
          selector = Shift.map category selector,
          selectorInfo = Shift.map category selectorInfo,
          arguments = Shift.map category <$> arguments
        }
    Method {methodPosition, method, evidence, instanciation, methodInfo, arguments} ->
      Method
        { methodPosition,
          method = Shift.map category method,
          evidence = Shift.map category evidence,
          instanciation = Shift.map category instanciation,
          methodInfo = Shift.map category methodInfo,
          arguments = Shift.map category <$> arguments
        }

-- |
-- What a variable is given, where it is now. A use of a definition by one
-- of the group it is defined with is given what the group was: see
-- 'Shift.grouped'.
given ::
  Shift.Category scope scope' ->
  Term.Index scope ->
  Inferred Simple.Instanciation stage scope ->
  Inferred Simple.Instanciation stage scope'
given category variable = \case
  Solved (parameters Instanciation.::<> Instanciation.Mono {})
    | Just evidence <- Shift.grouped category variable ->
        Solved
          ( fmap (Shift.map category) parameters
              Instanciation.::<> Instanciation.Instanciation
                ( Strict.Vector.fromList
                    [ Evidence.Variable
                        { variable = Evidence.Index assumed,
                          instanciation = Strict.Vector.empty Instanciation.::<> Instanciation.Mono {levity = Core.Type.strict}
                        }
                    | assumed <- evidence
                    ]
                )
          )
  instanciation -> Shift.map category instanciation

instance (Foldable arguments) => FreeTermVariables (CallHead arguments) where
  freeTermVariables target = \case
    Variable {variable, arguments} ->
      FreeVariables.term target variable ++ foldMap (freeTermVariables target) arguments
    Constructor {arguments} -> foldMap (freeTermVariables target) arguments
    Selector {arguments} -> foldMap (freeTermVariables target) arguments
    Method {arguments} -> foldMap (freeTermVariables target) arguments

instance (Functor arguments) => Connect (CallHead arguments) where
  connect = \case
    Variable {variablePosition, variable, instanciation, arguments} ->
      Variable
        { variablePosition,
          variable,
          instanciation,
          arguments = connect <$> arguments
        }
    Constructor {constructorPosition, constructor, constructorInfo, arguments} ->
      Constructor
        { constructorPosition,
          constructor,
          constructorInfo,
          arguments = connect <$> arguments
        }
    Selector {selectorPosition, selector, selectorInfo, arguments} ->
      Selector
        { selectorPosition,
          selector,
          selectorInfo,
          arguments = connect <$> arguments
        }
    Method {methodPosition, method, evidence, instanciation, methodInfo, arguments} ->
      Method
        { methodPosition,
          method,
          evidence,
          instanciation,
          methodInfo,
          arguments = connect <$> arguments
        }
  seperate = \case
    Variable {variablePosition, variable, instanciation, arguments} ->
      Variable
        { variablePosition,
          variable,
          instanciation,
          arguments = seperate <$> arguments
        }
    Constructor {constructorPosition, constructor, constructorInfo, arguments} ->
      Constructor
        { constructorPosition,
          constructor,
          constructorInfo,
          arguments = seperate <$> arguments
        }
    Selector {selectorPosition, selector, selectorInfo, arguments} ->
      Selector
        { selectorPosition,
          selector,
          selectorInfo,
          arguments = seperate <$> arguments
        }
    Method {methodPosition, method, evidence, instanciation, methodInfo, arguments} ->
      Method
        { methodPosition,
          method,
          evidence,
          instanciation,
          methodInfo,
          arguments = seperate <$> arguments
        }
