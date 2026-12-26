-- |
-- The methods of a derived @Enum@ instance, for a type whose constructors
-- have no fields, written as Core expressions: @fromEnum@ and @toEnum@ go by
-- the position of the constructor, and @enumFrom@ and @enumFromThen@ stop
-- at the last or the first constructor. The other methods are the class's
-- own.
module Semantic.Check.Derive.Enum where

import qualified Core.Tree.Type as Levity (lazy)
import {-# SOURCE #-} qualified Builtin.Enum as Enum
import Control.Monad.ST (ST)
import qualified Core.Tree.Class as Class
import Core.Tree.Data (Data)
import Core.Tree.Evidence (Evidence)
import qualified Core.Tree.Evidence as Evidence
import Core.Tree.Expression (Expression, lambdaVariable)
import qualified Core.Representation as Representation (Representation (Boxed))
import qualified Core.Tree.Expression as Expression
import qualified Core.Tree.Instanciation as Instanciation
import qualified Core.Tree.Statements as Statements
import qualified Core.Tree.Type as Simple (TypeF (Variable))
import qualified Core.Tree.TypeLambda as TypeLambda
import Data.Foldable (toList)
import qualified Data.Vector.Strict as Strict
import qualified Data.Vector.Strict as Strict.Vector
import Error (derivingNonEnum)
import Semantic.Check.Context (Context)
import Semantic.Check.Instanciate.Constructor (ConstructorInstance (..))
import qualified Semantic.Check.Instanciate.Constructor as ConstructorInstance
import Semantic.Check.Instanciate.Data (DataInstance (..))
import Semantic.Check.Simple.Data (instanciateMark)
import qualified Semantic.Check.Temporary.ConstructorInfo as ConstructorInfo
import qualified Semantic.Check.Temporary.Pattern as Apart (building)
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Evidence as Index.Evidence
import qualified Semantic.Index.Local as Local
import qualified Semantic.Index.Method as Method
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment (..), Local)
import Semantic.Shift (shift)
import Semantic.Stage (Check)
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import Semantic.Tree.Info.Constructor (ConstructorInfo (..))
import Semantic.Tree.MethodConcrete (Auto, MethodConcrete (Generated))
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)
import Prelude hiding (Eq)

fromEnum' ::
  Context s scope ->
  Type2.Index scope ->
  Strict.Vector (ConstructorInstance s scope) ->
  Unify.Solve s (Expression scope)
fromEnum' context typeIndex constructors = do
  let toIntN constructorIndex constructor =
        do
          info <- ConstructorInfo.solve context $ ConstructorInstance.info constructor
          let index =
                Constructor.Index
                  { typeIndex,
                    constructorIndex
                  }
          case info of
            ConstructorInfo {levities} ->
              pure
                Statements.Bind
                  { constructor = shift index,
                    levities = shift <$> levities,
                    check = lambdaVariable,
                    thenx =
                      Statements.Done
                        { done = Expression.int constructorIndex
                        }
                  }
            Holding {} -> error "a derived instance of a constructor that holds evidence"
            Newtype {} ->
              pure
                Statements.Done
                  { done = Expression.int 0
                  }
  declarations <- sequence $ zipWith toIntN [0 ..] (toList constructors)
  pure $
    Expression.lambda $
      Expression.Join
        { statements =
            let branch left right = Statements.Branch {left, right}
             in foldr branch Statements.Bottom declarations
        }

toEnum' ::
  Context s scope ->
  Position ->
  Type2.Index scope ->
  DataInstance s scope ->
  Strict.Vector (ConstructorInstance s scope) ->
  ST s (Unify.Solve s (Expression scope))
toEnum' context position typeIndex datax constructors
  | let singleton ConstructorInstance {entries} = null entries,
    all singleton constructors = do
      made <- traverse (Apart.building "Enum" context position datax) constructors
      pure $ do
        let fromInt constructorIndex made =
              do
                info <- ConstructorInfo.solve context made
                let index =
                      Constructor.Index
                        { typeIndex,
                          constructorIndex = constructorIndex
                        }
                pure $
                  let eqInt =
                        Evidence.Variable
                          { variable = Index.Evidence.Direct Type2.Eq Type2.Int,
                            instanciation = Instanciation.monoLazy
                          }
                      check = Expression.eq eqInt lambdaVariable $ Expression.int constructorIndex
                      done = Expression.simplifyConstructorExact (shift index) (shift info) Strict.Vector.empty
                   in Statements.ifx check done
        declarations <- sequence $ zipWith fromInt [0 ..] (toList made)
        pure $
          Expression.lambda $
            Expression.Join
              { statements =
                  let branch left right = Statements.Branch {left, right}
                   in foldr branch Statements.Bottom declarations
              }
toEnum' _ position _ _ _ = derivingNonEnum position

fromEnum,
  toEnum ::
    Context s (Local ':+ scope) ->
    Position ->
    Type2.Index scope ->
    Data scope ->
    ST s (Unify.Solve s (MethodConcrete Auto layout Check scope))
fromEnum context position typeIndex datax = do
  DataInstance {types, constructors} <- instanciateMark context position (shift datax)
  let unify index typex = Unify.unify context position typex (Simple.Variable $ Local.Local index)
  sequence $ zipWith unify [0 ..] (toList types)
  pure $ do
    body <- do
      fromEnum <- fromEnum' context (shift typeIndex) constructors
      pure fromEnum
    pure $ Generated $ Solved $ TypeLambda.monoLazy body
toEnum context position typeIndex datax = do
  datay@DataInstance {types, constructors} <- instanciateMark context position (shift datax)
  let unify index typex = Unify.unify context position typex (Simple.Variable $ Local.Local index)
  sequence $ zipWith unify [0 ..] (toList types)
  body <- toEnum' context position (shift typeIndex) datay constructors
  pure $ do
    body <- body
    pure $ Generated $ Solved $ TypeLambda.monoLazy $ body

-- |
-- Everything from a constructor on: @enumFrom x = enumFromTo x last@. What
-- the class has by default asks for what comes after the constructor, and
-- the last one has nothing after it.
enumFrom ::
  Context s (Local ':+ scope) ->
  Position ->
  Evidence (Local ':+ scope) ->
  Type2.Index scope ->
  Data scope ->
  ST s (Unify.Solve s (MethodConcrete Auto layout Check scope))
enumFrom context position evidence typeIndex datax = do
  datay@DataInstance {types, constructors} <- instanciateMark context position (shift datax)
  let unify index typex = Unify.unify context position typex (Simple.Variable $ Local.Local index)
  sequence $ zipWith unify [0 ..] (toList types)
  maxMade <- Apart.building "Enum" context position datay (Strict.Vector.last constructors)
  pure $ do
    maxInfo <- ConstructorInfo.solve context maxMade
    let max =
          shift $
            Expression.simplifyConstructorExact
              Constructor.Index
                { typeIndex = shift typeIndex,
                  constructorIndex = length constructors - 1
                }
              maxInfo
              Strict.Vector.empty
        body =
          Expression.Lambda
            { representation = Representation.Boxed,
              parameterLevity = Levity.lazy,
              body =
                Expression.Method
                  { method = Method.enumFromTo,
                    evidence = shift evidence,
                    instanciation = Strict.Vector.empty Instanciation.::<> Instanciation.Mono {levity = Levity.lazy},
                    constraintCount = Class.info $ Enum.definition
                  }
                  `Expression.call` Expression.lambdaVariable
                  `Expression.call` max
            }
    pure $ Generated $ Solved $ TypeLambda.mono Levity.lazy body

enumFromThen ::
  Context s (Local ':+ scope) ->
  Position ->
  Evidence (Local ':+ scope) ->
  Type2.Index scope ->
  Data scope ->
  ST s (Unify.Solve s (MethodConcrete Auto layout Check scope))
enumFromThen context position evidence typeIndex datax = do
  datay@DataInstance {types, constructors} <- instanciateMark context position (shift datax)
  let unify index typex = Unify.unify context position typex (Simple.Variable $ Local.Local index)
  sequence $ zipWith unify [0 ..] (toList types)
  minMade <- Apart.building "Enum" context position datay (Strict.Vector.head constructors)
  maxMade <- Apart.building "Enum" context position datay (Strict.Vector.last constructors)
  pure $ do
    minInfo <- ConstructorInfo.solve context minMade
    maxInfo <- ConstructorInfo.solve context maxMade
    fromEnum <- fromEnum' context (shift typeIndex) constructors
    let max =
          shift $
            shift $
              Expression.simplifyConstructorExact
                Constructor.Index
                  { typeIndex = shift typeIndex,
                    constructorIndex = length constructors - 1
                  }
                maxInfo
                Strict.Vector.empty
        min =
          shift $
            shift $
              Expression.simplifyConstructorExact
                Constructor.Index
                  { typeIndex = shift typeIndex,
                    constructorIndex = 0
                  }
                minInfo
                Strict.Vector.empty
        condition =
          Expression.lessThenEqualInt
            (shift (shift fromEnum) `Expression.call` shift Expression.lambdaVariable)
            (shift (shift fromEnum) `Expression.call` Expression.lambdaVariable)
        body =
          Expression.Lambda
            { representation = Representation.Boxed,
              parameterLevity = Levity.lazy,
              body =
                Expression.Lambda
                  { representation = Representation.Boxed,
                    parameterLevity = Levity.lazy,
                    body =
                      Expression.Method
                        { method = Method.enumFromThenTo,
                          evidence = shift $ shift evidence,
                          instanciation = Instanciation.monoLazy,
                          constraintCount = Class.info $ Enum.definition
                        }
                        `Expression.call` shift Expression.lambdaVariable
                        `Expression.call` Expression.lambdaVariable
                        `Expression.call` Expression.ifx condition max min
                  }
            }
    pure $ Generated $ Solved $ TypeLambda.monoLazy body
