{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A definition of a term in Core: its name, its definition as a type
-- lambda over an expression, its type, and how many arguments it takes.
-- Also the simplifying of a checked declaration into one, foreign imports
-- and exports among them.
module Core.Tree.Declaration where

import Core.Arity (Arity)
import qualified Core.Arity as Arity (measure)
import qualified Core.Foreign as Foreign
import qualified Core.Substitute as Substitute
import Core.Tree.Expression (Expression)
import qualified Core.Tree.Expression as Expression
import Core.Tree.Forall (Forall)
import qualified Core.Tree.Forall as Forall
import qualified Core.Tree.Statements as Statements
import Core.Tree.TypeLambda (TypeLambda, TypeLambdaOver (..))
import qualified Core.Tree.TypeLambda as TypeLambda
import Data.Functor.Identity (Identity (..))
import Data.Void (Void)
import qualified Semantic.Index.Term as Semantic.Term
import Semantic.Layout (Normal)
import Semantic.Shift (shift)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import Semantic.Tree.Combinators.Implicit (Implicit (..))
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import Semantic.Tree.Declaration (Key (..))
import qualified Semantic.Tree.Declaration as Semantic (Declaration (..))
import qualified Semantic.Tree.Definition2 as Semantic (Choice (..), Definition2 (Definition, Piece))
import qualified Semantic.Tree.Definition2 as Semantic.Definition2
import qualified Semantic.Tree.Definition3 as Semantic (Definition3 (..))
import qualified Semantic.Tree.Definition4 as Semantic (Definition4 (..))
import qualified Semantic.Tree.Expression as Semantic (Expression)
import qualified Semantic.Tree.Pattern as Pattern
import qualified Semantic.Tree.Scheme as Semantic (Scheme)

data Declaration scope = Declaration
  { name :: !Key,
    definition :: TypeLambda scope,
    typex :: Forall scope,
    -- | How many arguments the definition takes: see "Core.Arity". It is
    -- worked out when the definition is made and goes with it from then on.
    arity :: Arity
  }
  deriving (Show)

instance Shift0.Functor Declaration where
  map = Shift.mapDefault

instance Shift.Functor Declaration where
  map = Substitute.mapDefault

instance Substitute.Functor Declaration where
  map category Declaration {name, definition, typex, arity} =
    Declaration
      { name,
        definition = Substitute.map category definition,
        typex = Substitute.map category typex,
        arity
      }

simplify ::
  Semantic.Declaration Identity Void locality Identity Normal Check scope ->
  Declaration scope
simplify = \case
  Semantic.Declaration
    { name,
      definition,
      typex
    } ->
      let solved = case typex of Identity (Solved typex) -> typex
          simple = case definition of
            _ Semantic.::: Identity (Identity (Check definition)) ->
              TypeLambda.map (TypeLambda.Map (definition3 solved)) definition
       in Declaration
            { name,
              definition = simple,
              typex = solved,
              arity = Arity.measure simple
            }
  where
    definition3 :: Forall scope' -> Semantic.Definition3 mark Normal Check scope -> Expression scope
    definition3 solved (Semantic.Label _ definition) = definition2 solved definition

    definition2 :: Forall scope' -> Semantic.Definition2 source mark Normal Check scope -> Expression scope
    definition2 solved = \case
      Semantic.Definition2.Foreign Semantic.Definition2.ForeignCall {foreignPosition, target, symbol, marshalled} ->
        Expression.Foreign {foreignCall = maybe (Foreign.call foreignPosition target symbol solved) id marshalled}
      Semantic.Definition2.Exported Semantic.Definition2.ForeignCall {foreignPosition, target, symbol, marshalled} exported ->
        Expression.ForeignExport
          { foreignCall = maybe (Foreign.call foreignPosition target symbol solved) id marshalled,
            exported = definition2 solved exported
          }
      Semantic.Definition definition -> Expression.simplify definition
      Semantic.Piece
        Semantic.Choice
          { index,
            indexInstanciation = Solved indexInstanciation,
            patternx,
            bound,
            instanciation = Solved instanciation
          } ->
          Expression.Join
            { statements =
                Statements.letBind
                  (Pattern.anonymize patternx)
                  (TypeLambda.monoLazy Expression.Variable {variable = index, instanciation = indexInstanciation})
                  Statements.Done
                    { done =
                        Expression.Variable
                          { variable = Semantic.Term.Pattern bound,
                            instanciation = shift instanciation
                          }
                    }
            }
      Semantic.Definition2.Shared shared -> Expression.simplify shared

-- |
-- A definition the compiler makes, of a scheme.
made :: TypeLambda scope -> Forall scope -> Declaration scope
made definition typex =
  Declaration
    { name = Unnamed 0,
      definition,
      typex,
      arity = Arity.measure definition
    }

annotation ::
  TypeLambdaOver (Semantic.Expression Normal Check) scope ->
  Semantic.Scheme position Check scope ->
  Declaration scope
annotation TypeLambdaOver {parameters, constraints, result} scheme =
  Declaration
    { name = Unnamed 0,
      definition,
      typex = Forall.simplify scheme,
      arity = Arity.measure definition
    }
  where
    definition =
      TypeLambdaOver
        { parameters,
          constraints,
          result = Expression.simplify result
        }
