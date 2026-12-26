{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- A type scheme, as a signature writes it: its type variables, its context,
-- and its type. The variables are those of a written @forall@, or, when
-- there is none ('implicit'), the ones it uses that are not already in
-- scope.
module Semantic.Tree.Scheme where

import qualified Data.Vector.Strict as Strict (Vector)
import Semantic.FreeVariables (FreeTypeVariables (..))
import qualified Semantic.FreeVariables as FreeVariables
import Semantic.Scope (Environment ((:+)), Local)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (IsResolve)
import Semantic.Tree.Constraints (Constraints)
import qualified Semantic.Tree.Constraints as Constraints
import Semantic.Tree.Type (Type)
import Semantic.Tree.Type as Type (anonymize)
import Semantic.Tree.TypePattern (TypePattern)
import qualified Semantic.Tree.TypePattern as TypePattern

data Scheme position stage scope = Scheme
  { startPosition :: !position,
    implicit :: !Bool,
    -- | The variables, in their own scope: the kind of one may name another,
    -- as in @forall (r :: Representation) (a :: TYPE r)@.
    parameters :: !(Strict.Vector (TypePattern position stage (Local ':+ scope))),
    constraints :: !(Constraints position stage scope),
    result :: !(Type position stage (Local ':+ scope))
  }
  deriving (Show)

-- The context is written out because the @hs-boot@ file declares this instance
-- too, and GHC only takes the two as the same when their contexts are in the
-- same order. The order that a @deriving@ clause infers depends on the version
-- of GHC: 9.14.1 puts these the other way round.
deriving instance (Eq position, IsResolve stage) => Eq (Scheme position stage scope)

instance Shift0.Functor (Scheme position stage) where
  map = Shift.mapDefault

instance Shift.Functor (Scheme position stage) where
  map category Scheme {startPosition, implicit, parameters, constraints, result} =
    Scheme
      { startPosition,
        implicit,
        parameters = Shift.map (Shift.Over category) <$> parameters,
        constraints = Shift.map category constraints,
        result = Shift.map (Shift.Over category) result
      }

instance FreeTypeVariables (Scheme position) where
  freeTypeVariables target Scheme {parameters, constraints, result} =
    concat
      [ foldMap (foldMap (freeTypeVariables (FreeVariables.Over target)) . TypePattern.kind) parameters,
        freeTypeVariables target constraints,
        freeTypeVariables (FreeVariables.Over target) result
      ]

anonymize :: Scheme position stage scope -> Scheme () stage scope
anonymize Scheme {implicit, parameters, constraints, result} =
  Scheme
    { startPosition = (),
      implicit,
      parameters = TypePattern.anonymize <$> parameters,
      constraints = Constraints.anonymize constraints,
      result = Type.anonymize result
    }
