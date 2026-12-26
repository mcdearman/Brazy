{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A type variable where it is bound, by a @forall@ or as a parameter of a
-- type or instance, with the kind written for it, if there is one, and its
-- kind once checked.
module Semantic.Tree.TypePattern where

import qualified Core.Tree.Type as Simple (Type)
import qualified Data.Strict.Maybe as Strict (Maybe)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check, IsResolve)
import Semantic.Tree.Combinators.Inferred (Inferred (..), get)
import Semantic.Tree.Type (Type)
import qualified Semantic.Tree.Type as Type (anonymize)
import Syntax.Variable (VariableIdentifier)

data TypePattern position stage scope = TypePattern
  { position :: !position,
    name :: !VariableIdentifier,
    kind :: !(Strict.Maybe (Type position stage scope)),
    typex :: !(Inferred Simple.Type stage scope)
  }
  deriving (Show)

-- Equality must ignore variable names
instance (Eq position, IsResolve stage) => Eq (TypePattern position stage scope) where
  TypePattern {position, kind} == TypePattern {position = position', kind = kind'} =
    position == position' && kind == kind'

instance Shift0.Functor (TypePattern position stage) where
  map = Shift.mapDefault

instance Shift.Functor (TypePattern position stage) where
  map category TypePattern {position, name, kind, typex} =
    TypePattern
      { position,
        name,
        kind = Shift.map category <$> kind,
        typex = Shift.map category typex
      }

anonymize :: TypePattern position stage scope -> TypePattern () stage scope
anonymize TypePattern {name, kind, typex} =
  TypePattern
    { position = (),
      name,
      kind = Type.anonymize <$> kind,
      typex
    }

typex' :: TypePattern position Check scope -> Simple.Type scope
typex' = get . typex
