-- |
-- Evidence in Core that a class holds of a type, which is passed for a
-- constraint: evidence in scope, a superclass of other evidence, evidence
-- a constructor holds, or a function of evidence and its application. The
-- type checker builds it with logical variables; finished evidence has none.
module Core.Tree.Evidence (Evidence, EvidenceF (..)) where

import qualified Core.Evidence.Substitute as Evidence.Substitute
import qualified Core.Substitute as Substitute
import {-# SOURCE #-} Core.Tree.Instanciation (InstanciationF, StrategyF (..))
import {-# SOURCE #-} qualified Core.Tree.Instanciation as Instanciation
import qualified Core.Tree.Type as Type
import qualified Data.Strict.Maybe as Strict
import qualified Data.Vector.Strict as Strict.Vector
import Data.Void (Void)
import qualified Semantic.Index.Evidence as Evidence
import qualified Semantic.Index.Term as Term
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0

type Evidence = EvidenceF Void Void

data EvidenceF logicalEvidence logicalType scope
  = Logical !logicalEvidence
  | Variable
      { variable :: !(Evidence.Index scope),
        instanciation :: !(InstanciationF logicalEvidence logicalType scope)
      }
  | Super
      { base :: !(EvidenceF logicalEvidence logicalType scope),
        index :: !Int
      }
  | -- | Evidence that a value holds, and that a match on the value's
    -- constructor names: a constructor that requires something of its types
    -- keeps the evidence for it with what it holds.
    Held
      { term :: !(Term.Index scope)
      }
  | -- | Evidence for something that holds given every type: a function of
    -- the evidence that is required of the type, which is so many things.
    -- The body has that evidence as what its innermost scope assumes.
    Abstract
      { count :: !Int,
        body :: !(EvidenceF logicalEvidence logicalType (Scope.Local 'Scope.:+ scope))
      }
  | -- | Such evidence, given what it requires.
    Applied
      { function :: !(EvidenceF logicalEvidence logicalType scope),
        arguments :: ![EvidenceF logicalEvidence logicalType scope]
      }
  deriving (Show)

instance
  (Show logicalEvidence, Show logicalType) =>
  Scope.Show (EvidenceF logicalEvidence logicalType)
  where
  showsPrec = showsPrec

instance Shift0.Functor (EvidenceF logicalEvidence logicalType) where
  map = Shift.mapDefault

instance Shift.Functor (EvidenceF logicalEvidence logicalType) where
  map category = \case
    Logical logical -> Logical logical
    Variable {variable, instanciation} ->
      Variable
        { variable = Shift.map category variable,
          instanciation = Shift.map category instanciation
        }
    Super {base, index} ->
      Super
        { base = Shift.map category base,
          index
        }
    Held {term} -> Held {term = Shift.map category term}
    Abstract {count, body} -> Abstract {count, body = Shift.map (Shift.Over category) body}
    Applied {function, arguments} ->
      Applied {function = Shift.map category function, arguments = Shift.map category <$> arguments}

instance
  (logicalEvidence ~ Void, logicalType ~ Void) =>
  Substitute.Functor (EvidenceF logicalEvidence logicalType)
  where
  map = Evidence.Substitute.mapDefault

instance Evidence.Substitute.Functor EvidenceF where
  map category = \case
    Logical logical -> Logical (Evidence.Substitute.mapEvidence category logical)
    Variable {variable, instanciation = parameters Instanciation.::<> strategy}
      | Evidence.Index variable <- variable,
        category <- Evidence.Substitute.category category,
        Strict.Just evidence <- Substitute.lookupEvidence category variable ->
          if
            | Mono {levity = Type.Constructor Type2.Strict} <- strategy,
              Strict.Vector.null parameters ->
                evidence
            | otherwise ->
                error "evidence parameters must not have variables and must be strict during substitution"
    Variable {variable, instanciation} ->
      Variable
        { variable = Shift.map (Evidence.Substitute.general category) variable,
          instanciation = Evidence.Substitute.map category instanciation
        }
    Super {base, index} ->
      Super
        { base = Evidence.Substitute.map category base,
          index
        }
    Held {term} -> Held {term = Shift.map (Evidence.Substitute.general category) term}
    Abstract {count, body} ->
      Abstract {count, body = Evidence.Substitute.map (Evidence.Substitute.mapCategory Substitute.over category) body}
    Applied {function, arguments} ->
      Applied
        { function = Evidence.Substitute.map category function,
          arguments = Evidence.Substitute.map category <$> arguments
        }

{-# UnorderedRecords Variable, Super, Abstract, Applied #-}
