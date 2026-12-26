{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What the checker keeps to count the uses of linear names, where the
-- @LinearTypes@ extension is on: for each name bound at a multiplicity that
-- may be @One@, how often it has been used so far, and, in the context, the
-- multiplicities of the arguments that what is being checked is inside.
-- "Semantic.Check.Linear" does the counting.
module Semantic.Check.Binding.Linear where

import Data.STRef (STRef)
import qualified Core.Type.Substitute as Type.Substitute
import qualified Semantic.Unify as Unify (Type)
import Semantic.Scope (Environment (..))
import qualified Semantic.Shift0 as Shift0
import Syntax.Position (Position)
import Syntax.Variable (Variable)

-- |
-- How often a linear name has been used so far: a number of times, or a
-- different number of times in different branches.
data Use
  = Use !Int
  | Uneven
  deriving (Eq)

-- |
-- A name that is counted: what it is bound at, how many arguments the
-- context was inside where it was bound, and how often it has been used.
data Counted s scope = Counted
  { multiplicity :: !(Unify.Type s scope),
    depth :: !Int,
    use :: !(STRef s Use),
    name :: !Variable,
    position :: !Position,
    -- | Whether it is a local definition, which is counted if it holds
    -- what is linear, rather than a name bound by a pattern.
    defined :: !Bool
  }

instance Shift0.Functor (Counted s) where
  map category Counted {multiplicity, depth, use, name, position, defined} =
    Counted
      { multiplicity = Type.Substitute.shiftWith category multiplicity,
        depth,
        use,
        name,
        position,
        defined
      }

-- |
-- What the context holds for counting: whether names are counted at all,
-- the multiplicities of the arguments that this is inside, the innermost
-- first, and the uses of the names in scope that are counted.
data Linearity s scope = Linearity
  { counting :: !Bool,
    scaling :: ![Unify.Type s scope],
    active :: ![STRef s Use]
  }

-- |
-- Where nothing is counted, or where counting starts: at the top of a
-- module's definitions.
start :: Bool -> Linearity s scope
start counting = Linearity {counting, scaling = [], active = []}

-- |
-- The same, from inside one more scope.
shift :: Linearity s scope -> Linearity s (scope' ':+ scope)
shift Linearity {counting, scaling, active} =
  Linearity {counting, scaling = map Type.Substitute.shift scaling, active}

-- |
-- The same, from one scope further out, where the context is only used to
-- make types the same: the multiplicities of what this is inside are not
-- needed there.
outward :: Linearity s (scope' ':+ scope) -> Linearity s scope
outward Linearity {counting, active} = Linearity {counting, scaling = [], active}
