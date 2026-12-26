{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What is known of a constructor where it is used, once checking is done,
-- for Core to lay it out: the levity of each thing it holds, or that it is
-- a newtype's, or the evidence it holds for what it requires of its types.
-- The checked tree carries it at each use. While checking, it is the one in
-- "Semantic.Check.Temporary.ConstructorInfo".
module Semantic.Tree.Info.Constructor where

import Core.Representation (Representation (Boxed))
import qualified Core.Representation as Representation (ofLevity)
import Core.Tree.Evidence (Evidence)
import qualified Core.Tree.Type as Core
import qualified Data.Vector.Strict as Strict
import qualified Data.Vector.Strict as Strict.Vector ((!))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0

data ConstructorInfo scope
  = ConstructorInfo
      { levities :: !(Strict.Vector (Core.Type scope))
      }
  | Newtype
  | -- | A constructor that is used to make a value, when it requires
    -- something of its types. The evidence for that is what it holds last,
    -- after what it is given, and the last of the levities are for it.
    Holding
      { levities :: !(Strict.Vector (Core.Type scope)),
        held :: !(Strict.Vector (Evidence scope))
      }
  deriving (Show)

instance Scope.Show ConstructorInfo where
  showsPrec = showsPrec

entryCount :: ConstructorInfo scope -> Int
entryCount ConstructorInfo {levities} = length levities
entryCount Newtype = 1
entryCount Holding {levities, held} = length levities - length held

-- |
-- How one of the things a constructor holds is kept.
kept :: ConstructorInfo scope -> Int -> Representation
kept info index = case info of
  Newtype -> Boxed
  ConstructorInfo {levities} -> Representation.ofLevity (levities Strict.Vector.! index)
  Holding {levities} -> Representation.ofLevity (levities Strict.Vector.! index)

instance Shift0.Functor ConstructorInfo where
  map = Shift.mapDefault

instance Shift.Functor ConstructorInfo where
  map category = \case
    ConstructorInfo {levities} ->
      ConstructorInfo
        { levities = Shift.map category <$> levities
        }
    Newtype -> Newtype
    Holding {levities, held} ->
      Holding
        { levities = Shift.map category <$> levities,
          held = Shift.map category <$> held
        }
