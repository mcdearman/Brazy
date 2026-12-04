{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What is known of a record update, while checking: what is known of each
-- constructor is still being worked out. Solving it gives the one in
-- "Semantic.Tree.Info.Update".
module Semantic.Check.Temporary.UpdateInfo where

import qualified Data.Strict.Maybe as Strict (Maybe)
import qualified Data.Vector.Strict as Strict (Vector)
import {-# SOURCE #-} Semantic.Check.Context (Context)
import qualified Semantic.Tree.Info.Update as Solved
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

data UpdateInfo s scope
  = Newtype
  | Updates
      { position :: !Position,
        updates :: !(Strict.Vector (Update s scope))
      }

data Update s scope = Update
  { levities :: !(Strict.Vector (Unify.Type s scope)),
    selectorIndexes :: !(Strict.Vector (Strict.Maybe Int))
  }

solve :: Context s scope -> UpdateInfo s scope -> Unify.Solve s (Solved.UpdateInfo scope)
solve context = \case
  Newtype -> pure Solved.Newtype
  Updates {position, updates} -> do
    updates <- traverse (solveUpdate context position) updates
    pure Solved.Updates {updates}

solveUpdate :: Context s scope -> Position -> Update s scope -> Unify.Solve s (Solved.Update scope)
solveUpdate context position Update {levities, selectorIndexes} = do
  levities <- traverse (Unify.solve context position) levities
  pure Solved.Update {levities, selectorIndexes}
