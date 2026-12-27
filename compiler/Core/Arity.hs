{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- How many arguments a definition takes.
--
-- A function of several arguments is a function that gives back a function,
-- and nothing in a type says how a definition of one was written: as
-- functions inside functions, which can be given every argument at once, or
-- as something that works a function out. That is found here, once, when a
-- definition is made, and kept with it.
--
-- What is counted is what is written: the functions a definition is made
-- of, one inside the next. They are counted through what is nothing when a
-- program runs, or next to nothing:
--
-- * a newtype;
-- * the one way out of a match that matches nothing, which is how what is
--   written after an @=@ comes from the check;
-- * the definitions of a @where@ that has none;
-- * and a name for a name, which is how an argument that was written as a
--   variable is called by that variable.
--
-- Whatever goes by what is counted here has to get to the functions the
-- same way: see "Core.Eta".
module Core.Arity (Arity (..), measure, alias, aliasing) where

import Core.Representation (Representation)
import Core.Tree.Constraints (ConstraintsF (..))
import qualified Core.Tree.Constraints as Constraints (parameters)
import {-# SOURCE #-} qualified Core.Tree.Declarations as Declarations (none)
import Core.Tree.Expression (Expression (..))
import Core.Tree.Instanciation (InstanciationF ((::<>)), StrategyF (Mono))
import qualified Core.Tree.Statements as Flow (Statements (..))
import Core.Tree.TypeLambda (TypeLambda, TypeLambdaOver (..))

data Arity = Arity
  { -- | How much evidence the definition requires, and how many
    -- parameters its scheme names. It is given all of them at once, before
    -- anything else.
    evidences :: !Int,
    -- | The functions the definition is, one inside the next: how each
    -- keeps what it is given.
    lambdas :: ![Representation]
  }
  deriving (Eq, Show)

measure :: TypeLambda scope -> Arity
measure TypeLambdaOver {constraints, result} =
  Arity
    { evidences = case constraints of
        Constraints required parameters -> length required + length parameters
        Value {} -> 0,
      -- The parameters a scheme names are bound by the first functions the
      -- definition is, which take them with the evidence.
      lambdas = drop (length (Constraints.parameters constraints)) (depth result)
    }
  where
    depth :: Expression scope' -> [Representation]
    depth = \case
      Lambda {representation, body} -> representation : depth body
      Wrap {wrapped = TypeLambdaOver {constraints = Value {}, result}} -> depth result
      Unwrap {expression} -> depth expression
      Join {statements} -> flow statements
      _ -> []
    flow :: Flow.Statements scope' -> [Representation]
    flow = \case
      Flow.Done {done} -> depth done
      Flow.Let {declarations, letBody} | Declarations.none declarations -> flow letBody
      Flow.LetOne {declaration, body} | aliasing declaration -> flow body
      _ -> []

-- |
-- Whether a definition with no constraints is only a name: see 'alias'.
aliasing :: TypeLambda scope -> Bool
aliasing = \case
  TypeLambdaOver {constraints = Value {}, result} -> alias result
  _ -> False

-- |
-- Whether an expression is only a name, so that a name for it is a name
-- for a name.
alias :: Expression scope -> Bool
alias = \case
  Variable {instanciation = _ ::<> Mono {}} -> True
  _ -> False
