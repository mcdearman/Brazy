{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A type variable that a declaration or a @forall@ brings into scope, with
-- its kind still being worked out. Solving it gives the kind it was found
-- to have.
module Semantic.Check.Temporary.TypePattern where

import qualified Semantic.Check.Binding.Linear as Linearity
import qualified Core.Type.Substitute as Type.Substitute
import qualified Data.Vector.Strict as Strict
import qualified Data.Vector.Strict as Strict.Vector
import Semantic.Check.Binding.Local (LocalBinding (..), shiftEquality)
import Semantic.Check.Context (Context (..), shiftDefaulting)
import qualified Semantic.Index.Table.Local as Local
import qualified Semantic.Index.Table.Term as Term
import qualified Semantic.Index.Table.Type as Type
import qualified Semantic.Label.Binding.Local as Label
import Semantic.Scope (Environment (..), Local)
import Semantic.Stage (Check)
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import qualified Semantic.Tree.TypePattern as Solved
import qualified Semantic.Unify as Unify
import Syntax.Lexer (VariableIdentifier)
import Syntax.Position (Position)

data TypePattern s scope = TypePattern
  { position :: !Position,
    typex :: !(Unify.Type s scope),
    name :: !VariableIdentifier
  }

augment :: Strict.Vector (TypePattern s scope) -> Context s scope -> Context s (Local ':+ scope)
augment scheme Context {termEnvironment, localEnvironment, typeEnvironment, equalities, defaulting, generalising, warnings, settling, linearity}
  | scheme <- Strict.Vector.toLazy scheme =
      Context
        { termEnvironment = Term.Local termEnvironment,
          localEnvironment = Local.Local (fmap wobbly scheme) localEnvironment,
          typeEnvironment = Type.Local typeEnvironment,
          equalities = shiftEquality <$> equalities,
          defaulting = shiftDefaulting defaulting,
          generalising,
          warnings,
          settling,
          linearity = Linearity.shift linearity
        }
  where
    wobbly
      TypePattern {name, typex = wobbly} =
        Wobbly
          { label = Label.LocalBinding {name},
            wobbly = Type.Substitute.shift wobbly
          }

solve :: Context s scope -> TypePattern s scope -> Unify.Solve s (Solved.TypePattern Position Check scope)
solve context TypePattern {position, name, typex} = do
  typex <- Unify.solve context position typex
  pure
    Solved.TypePattern
      { position,
        name,
        typex = Solved typex
      }
