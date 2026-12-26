{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What is known of a field selector where it is used, while checking: its
-- levities are types still being worked out. Solving it gives the one in
-- "Semantic.Tree.Info.Selector".
module Semantic.Check.Temporary.SelectorInfo where

import Core.Representation (Representation)
import qualified Data.Vector.Strict as Strict (Vector)
import {-# SOURCE #-} Semantic.Check.Context (Context)
import qualified Semantic.Tree.Info.Selector as Solved
import qualified Semantic.Unify as Unify (Solve, Type, solve)
import Syntax.Position (Position)

data SelectorInfo s scope
  = Newtype
  | Uniform
      { position :: !Position,
        levity :: !(Unify.Type s scope),
        whole :: !Representation
      }
  | Disjoint
      { position :: !Position,
        select :: !(Strict.Vector (Select s scope))
      }

data Select s scope
  = Select
      { entryCount :: !Int,
        specificLevity :: !(Unify.Type s scope),
        selection :: !Int
      }
  | Bottom
      { entryCount :: !Int
      }

solve :: Context s scope -> SelectorInfo s scope -> Unify.Solve s (Solved.SelectorInfo scope)
solve context = \case
  Newtype -> pure Solved.Newtype
  Uniform {position, levity, whole} -> do
    levity <- Unify.solve context position levity
    pure Solved.Uniform {levity, whole}
  Disjoint {position, select} -> do
    select <- traverse (solveSelect context position) select
    pure Solved.Disjoint {select}

solveSelect :: Context s scope -> Position -> Select s scope -> Unify.Solve s (Solved.Select scope)
solveSelect context position = \case
  Select {entryCount, specificLevity, selection} -> do
    specificLevity <- Unify.solve context position specificLevity
    pure Solved.Select {entryCount, specificLevity, selection}
  Bottom {entryCount} -> pure Solved.Bottom {entryCount}
