{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- The monomorphism restriction's second rule (the Haskell report, 4.5.5):
-- the type variables of a definition at the top of a module that the first
-- rule keeps from being generalized, as that of
--
-- > x = 1 + 2
--
-- are worked out by the uses of the definition in the whole module, and
-- only what is still not worked out after that is defaulted. Here
-- @f n = n + x@ with @f :: Int -> Int@ makes @x@ an @Int@.
--
-- Declarations are checked as they are first needed (see
-- "Graph.Topological"), so there is no moment when a module is done. What
-- stands for that moment is the moment a type variable of the top of a
-- module would be defaulted: before it is, every definition of the module
-- that is not being checked already is checked ('settle'). While a group of
-- definitions at the top of a module is solved, which is where such a
-- variable is defaulted, the others see the group's types as they are
-- being worked out ('showing'), as definitions inside a @let@ see each
-- other's, so that a use of @x@ can say what its variable is, and so that
-- a use of a definition that is being solved is no cycle.
module Semantic.Check.Monomorphic
  ( Shared,
    new,
    Monomorphic (..),
    at,
    shown,
    settle,
  )
where

import Control.Monad (unless)
import Control.Monad.ST (ST)
import Data.Foldable (for_)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.STRef (STRef, modifySTRef, newSTRef, readSTRef)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Semantic.Scope as Scope (Global)
import qualified Semantic.Unify as Unify

-- |
-- What the declarations at the top of one module share.
data Shared s = Shared
  { -- | The types of the groups being solved, by the place of the group's
    -- first definition among the module's declarations and the place of a
    -- definition in the group.
    showing :: !(STRef s (Map (Int, Int) (Unify.Forall s Scope.Global))),
    -- | The places of the declarations whose definitions are being checked.
    running :: !(STRef s (Set Int))
  }

new :: ST s (Shared s)
new = do
  showing <- newSTRef Map.empty
  running <- newSTRef Set.empty
  pure Shared {showing, running}

-- |
-- What the definition of a declaration at the top of a module does with
-- what is shared, given the declaration's place.
data Monomorphic s scope = Monomorphic
  { -- | Check a definition, marked as being checked.
    checking :: forall a. Int -> ST s a -> ST s a,
    -- | Solve a group of definitions, with their types shown to the others
    -- while it is.
    solving :: forall a. Int -> [Unify.Forall s scope] -> ST s a -> ST s a
  }

at :: Shared s -> Monomorphic s Scope.Global
at Shared {showing, running} =
  Monomorphic
    { checking = \index action -> do
        modifySTRef running (Set.insert index)
        result <- action
        modifySTRef running (Set.delete index)
        pure result,
      solving = \index types action -> do
        let keys = [(index, place) | place <- [0 .. length types - 1]]
        modifySTRef showing (Map.union (Map.fromList (zip keys types)))
        result <- action
        modifySTRef showing (\shown -> foldr Map.delete shown keys)
        pure result
    }

-- |
-- The type a definition of a group being solved is shown at, if it is, by
-- the place of the group's first definition and its place in the group.
shown :: Shared s -> Int -> Int -> ST s (Maybe (Unify.Forall s Scope.Global))
shown Shared {showing} index place = Map.lookup (index, place) <$> readSTRef showing

-- |
-- Check every definition of the module that is not being checked already,
-- given each declaration's place and what checks its definition.
settle :: Shared s -> [(Int, ST s ())] -> ST s ()
settle Shared {running} definitions =
  for_ definitions $ \(index, definition) -> do
    busy <- Set.member index <$> readSTRef running
    unless busy definition
