{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What is known of a constructor where it is used, while checking: the
-- levities and the evidence it holds are still being worked out. Solving it
-- gives the one in "Semantic.Tree.Info.Constructor".
module Semantic.Check.Temporary.ConstructorInfo where

import qualified Data.Vector.Strict as Strict
import {-# SOURCE #-} Semantic.Check.Context (Context)
import qualified Semantic.Tree.Info.Constructor as Solved
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

data ConstructorInfo s scope
  = ConstructorInfo
      { position :: !Position,
        levities :: !(Strict.Vector (Unify.Type s scope))
      }
  | Newtype
  | -- | See 'Solved.Holding'. The evidence is kept with where it is asked.
    Holding
      { position :: !Position,
        levities :: !(Strict.Vector (Unify.Type s scope)),
        held :: !(Strict.Vector (Position, Unify.Evidence s scope))
      }

solve :: Context s scope -> ConstructorInfo s scope -> Unify.Solve s (Solved.ConstructorInfo scope)
solve context = \case
  ConstructorInfo {position, levities} -> do
    levities <- traverse (Unify.solve context position) levities
    pure Solved.ConstructorInfo {levities}
  Newtype -> pure Solved.Newtype
  Holding {position, levities, held} -> do
    levities <- traverse (Unify.solve context position) levities
    held <- traverse (uncurry (Unify.solveEvidence context)) held
    pure Solved.Holding {levities, held}
