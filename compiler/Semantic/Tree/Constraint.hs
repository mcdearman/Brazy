{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- One constraint of a context. Either a class of one of the scheme's type
-- variables, perhaps applied to types, as in @Eq a@ or @Show (f a)@, with
-- the variable kept by its place in 'head'; an equality @t ~ u@, which
-- needs no evidence; or, under @SchemeParameters@, a parameter the scheme
-- names, @x :: a@, which is given with the evidence.
module Semantic.Tree.Constraint where

import qualified Data.Vector.Strict as Strict (Vector)
import Semantic.FreeVariables (FreeTypeVariables (..))
import qualified Semantic.FreeVariables as FreeTermVariables
import qualified Semantic.FreeVariables as FreeVariables
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment ((:+)), Local)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Tree.Type (Type)
import qualified Semantic.Tree.Type as Type (anonymize)
import {-# SOURCE #-} Semantic.Tree.Scheme (Scheme)
import {-# SOURCE #-} qualified Semantic.Tree.Scheme as Scheme (anonymize)
import Syntax.Variable (VariableIdentifier)
import Prelude hiding (head)

data Constraint position stage scope
  = Constraint
      { startPosition :: !position,
        classx :: !(Type2.Index scope),
        head :: !Int,
        arguments :: !(Strict.Vector (Type position stage (Local ':+ scope)))
      }
  | Equality
      { startPosition :: !position,
        left :: !(Type position stage (Local ':+ scope)),
        right :: !(Type position stage (Local ':+ scope))
      }
  | Parameter
      { startPosition :: !position,
        name :: !VariableIdentifier,
        scheme :: !(Scheme position stage (Local ':+ scope))
      }
  deriving (Show, Eq)

instance Shift0.Functor (Constraint position stage) where
  map = Shift.mapDefault

instance Shift.Functor (Constraint position stage) where
  map category = \case
    Constraint {startPosition, classx, head, arguments} ->
      Constraint
        { startPosition,
          classx = Shift.map category classx,
          head,
          arguments = fmap (Shift.map (Shift.Over category)) arguments
        }
    Equality {startPosition, left, right} ->
      Equality
        { startPosition,
          left = Shift.map (Shift.Over category) left,
          right = Shift.map (Shift.Over category) right
        }
    Parameter {startPosition, name, scheme} ->
      Parameter {startPosition, name, scheme = Shift.map (Shift.Over category) scheme}

instance FreeTypeVariables (Constraint position) where
  freeTypeVariables target = \case
    Constraint {classx, arguments} ->
      concat
        [ FreeVariables.type2 target classx,
          foldMap (freeTypeVariables $ FreeTermVariables.Over target) arguments
        ]
    Equality {left, right} ->
      concat
        [ freeTypeVariables (FreeTermVariables.Over target) left,
          freeTypeVariables (FreeTermVariables.Over target) right
        ]
    Parameter {scheme} -> freeTypeVariables (FreeTermVariables.Over target) scheme

anonymize :: Constraint position stage scope -> Constraint () stage scope
anonymize = \case
  Constraint {classx, head, arguments} ->
    Constraint
      { startPosition = (),
        classx,
        head,
        arguments = Type.anonymize <$> arguments
      }
  Equality {left, right} ->
    Equality
      { startPosition = (),
        left = Type.anonymize left,
        right = Type.anonymize right
      }
  Parameter {name, scheme} ->
    Parameter
      { startPosition = (),
        name,
        scheme = Scheme.anonymize scheme
      }
