{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- One equation of a function: its parameters, each a pattern that the rest
-- is in the scope of, and then its right-hand side.
module Semantic.Tree.Function where

import qualified Core.Tree.Type as Simple (Type)
import Semantic.Connect (Connect (..))
import Semantic.FreeVariables (FreeTermVariables (..))
import qualified Semantic.FreeVariables as FreeTermVariables
import Semantic.Scope (Environment ((:+)))
import qualified Semantic.Scope as Scope (Pattern)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Tree.Combinators.Inferred (Inferred)
import Semantic.Tree.Pattern (Pattern)
import Semantic.Tree.RightHandSide (RightHandSide)
import Syntax.Position (Position)

data Function layout stage scope
  = Plain
      {rightHandSide :: !(RightHandSide layout stage scope)}
  | Bound
      { functionPosition :: !Position,
        -- | The levity at which the function is given this argument, as
        -- its type says: strict for @!a -> b@ (see "Semantic.Check.Arrow").
        levity :: !(Inferred Simple.Type stage scope),
        patternx :: !(Pattern Position stage scope),
        function :: !(Function layout stage (Scope.Pattern ':+ scope))
      }
  deriving (Show)

instance Shift0.Functor (Function layout stage) where
  map = Shift.mapDefault

instance Shift.Functor (Function layout stage) where
  map category = \case
    Plain {rightHandSide} -> Plain {rightHandSide = Shift.map category rightHandSide}
    Bound {functionPosition, levity, patternx, function} ->
      Bound
        { functionPosition,
          levity = Shift.map category levity,
          patternx = Shift.map category patternx,
          function = Shift.map (Shift.Over category) function
        }

instance FreeTermVariables Function where
  freeTermVariables target = \case
    Plain {rightHandSide} -> freeTermVariables target rightHandSide
    Bound {function} -> freeTermVariables (FreeTermVariables.Over target) function

instance Connect Function where
  connect = \case
    Plain {rightHandSide} ->
      Plain
        { rightHandSide = connect rightHandSide
        }
    Bound {functionPosition, levity, patternx, function} ->
      Bound
        { functionPosition,
          levity,
          patternx,
          function = connect function
        }
  seperate = \case
    Plain {rightHandSide} ->
      Plain
        { rightHandSide = seperate rightHandSide
        }
    Bound {functionPosition, levity, patternx, function} ->
      Bound
        { functionPosition,
          levity,
          patternx,
          function = seperate function
        }
