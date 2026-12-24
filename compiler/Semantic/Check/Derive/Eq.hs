-- |
-- The @==@ of a derived @Eq@ instance, written as a Core expression: two
-- values are equal when they have the same constructor and its fields are
-- equal, each by the @Eq@ instance of its type.
module Semantic.Check.Derive.Eq where

import qualified Core.Type.Substitute as Type.Substitute
import Control.Monad.ST (ST)
import Core.Tree.Data (Data)
import Core.Tree.Expression (lambdaVariable)
import qualified Core.Tree.Expression as Expression
import qualified Core.Tree.Instanciation as Instanciation
import qualified Core.Tree.Statements as Statements
import qualified Core.Tree.Type as Simple (TypeF (Variable))
import qualified Core.Tree.Type as Type
import qualified Core.Tree.TypeLambda as TypeLambda
import Data.Foldable (toList)
import qualified Data.Vector.Strict as Strict.Vector
import Semantic.Check.Context (Context)
import Semantic.Tree.Info.Constructor (ConstructorInfo (..))
import Semantic.Check.Instanciate.Constructor (ConstructorInstance (..))
import qualified Semantic.Check.Instanciate.Constructor as ConstructorInstance
import Semantic.Check.Instanciate.Data (DataInstance (..))
import Semantic.Check.Instanciate.Entry (entry)
import Semantic.Check.Simple.Data (instanciateApart)
import qualified Semantic.Check.Temporary.ConstructorInfo as ConstructorInfo
import qualified Semantic.Check.Temporary.Pattern as Apart (apart)
import qualified Semantic.Index.Constructor as Constructor (Index (..))
import qualified Semantic.Index.Local as Local
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment (..), Local)
import Semantic.Shift (shift)
import qualified Semantic.Shift as Shift
import Semantic.Stage (Check)
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import Semantic.Tree.MethodConcrete (Auto, MethodConcrete (Generated))
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)
import Control.Monad (when)
import Error (derivingHidden)
import Prelude hiding (Eq)

equal ::
  Context s (Local ':+ scope) ->
  Position ->
  Type2.Index scope ->
  Data scope ->
  ST s (Unify.Solve s (MethodConcrete Auto layout Check scope))
equal context position typeIndex datax = do
  datay@DataInstance {types, constructors} <- instanciateApart context position (shift datax)
  let unify index typex = Unify.unify context position typex (Simple.Variable $ Local.Local index)
  sequence_ $ zipWith unify [0 ..] (toList types)
  let generate constructorIndex constructor@ConstructorInstance {entries} = do
        let types = entry <$> entries
        -- What the constructor requires of its types is known, and the
        -- evidence for it is what the first value holds, named as the
        -- match on it names it. That can only be had for the second value
        -- too if the constructor hides no type, which the two could hold
        -- differently.
        when (not (null (ConstructorInstance.asked constructor)) && not (null (ConstructorInstance.hidden constructor))) $
          derivingHidden position
        inside <- Apart.apart context position datay (shift typeIndex) constructor
        evidence <- traverse (Unify.constrain inside position Type2.Eq . Type.Substitute.shift) types
        pure $ do
          evidence <- traverse (Unify.solveEvidence inside position) evidence
          info <- ConstructorInfo.solve context $ ConstructorInstance.info constructor
          let index =
                Constructor.Index
                  { typeIndex,
                    constructorIndex
                  }
          pure $ case info of
            ConstructorInfo {levities} ->
              Statements.Bind
                { constructor = shift $ shift $ shift index,
                  levities = shift . shift <$> levities,
                  check = shift $ lambdaVariable,
                  thenx =
                    Statements.Bind
                      { constructor = shift $ shift $ shift $ shift index,
                        levities = shift . shift . shift <$> levities,
                        check = shift $ lambdaVariable,
                        thenx =
                          Statements.Done
                            { done =
                                let compare index evidence
                                      | levity <- levities Strict.Vector.! index,
                                        levity <- shift $ shift levity =
                                          Expression.eq
                                            (Shift.map (Shift.Shift Shift.:. Shift.FinishPattern Shift.:. Shift.Over (Shift.Shift Shift.:. Shift.Shift)) evidence)
                                            (shift $ Expression.patternVariableAt levity index)
                                            (Expression.patternVariableAt (shift levity) index)
                                 in foldr
                                      (Expression.&&)
                                      Expression.true
                                      (zipWith compare [0 ..] (toList evidence))
                            }
                      }
                }
            Holding {} -> error "a derived instance of a constructor that holds evidence"
            Newtype ->
              Statements.Done
                { done =
                    Expression.eq
                      (Shift.map (Shift.Unshift (error "evidence a newtype holds") Shift.:. Shift.Over (Shift.Shift Shift.:. Shift.Shift)) (Strict.Vector.head evidence))
                      Expression.Unwrap
                        { newtypex = shift $ shift $ shift typeIndex,
                          expression = shift $ lambdaVariable,
                          instanciation = Instanciation.monoStrict
                        }
                      Expression.Unwrap
                        { newtypex = shift $ shift $ shift typeIndex,
                          expression = lambdaVariable,
                          instanciation = Instanciation.monoStrict
                        }
                }
  definitions <- sequence $ zipWith generate [0 ..] (toList constructors)
  pure $ do
    definitions <- sequence definitions
    body <-
      pure $
        Expression.Lambda $
          Expression.Lambda $
            if null definitions
              then
                Expression.true
              else
                Expression.Join
                  { statements =
                      let branch left right = Statements.Branch {left, right}
                          done = Statements.Done {done = Expression.false}
                       in foldr branch done definitions
                  }
    pure $ Generated $ Solved $ TypeLambda.mono Type.lazy body
