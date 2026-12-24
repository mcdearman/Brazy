{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A field selector of a data type: where its field is in the first
-- constructor that has it, and whether every constructor holds it there
-- and in the same way ('Uniform', only for a @data@ type), or else where
-- each constructor holds it, if it does ('Disjoint'). Constructors may hold
-- a field of one name at different types; such a field is never uniform.
module Semantic.Tree.Selector where

import qualified Data.Strict.Maybe as Strict (Maybe)
import qualified Data.Vector.Strict as Strict (Vector)
import Syntax.Position (Position)
import Syntax.Variable (Variable)

data Selector
  = Selector
  { name :: !Variable,
    position :: !Position,
    first, index :: !Int,
    uniform :: !Uniform
  }
  deriving (Show)

data Uniform
  = Uniform
  | Disjoint
      { indexes :: !(Strict.Vector (Strict.Maybe Int)),
        -- | Whether every constructor that has it holds it at the same type,
        -- as written. Where they do not, the field can be taken out or
        -- updated by its name alone only at types that make them the same.
        alike :: !Bool
      }
  deriving (Show)
