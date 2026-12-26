-- |
-- Collecting the unknowns in a type that are still not worked out, for
-- them to become type variables when a type is generalized. With
-- 'Naming', the types that stand for themselves alone are collected too,
-- so that an error can name them.
module Semantic.Unify.Generalizable where

import qualified Data.Kind as Kind
import Data.Kind.Region (Region)
import Control.Monad.ST (ST)
import Core.Tree.Type (TypeF)
import qualified Core.Tree.Type as Type
import qualified Core.Tree.Forall as Forall (logicals)
import Data.STRef (STRef, readSTRef)
import Semantic.Check.Mask (Mask)
import qualified Semantic.Check.Mask as Mask
import Semantic.Scope (Environment (..))
import Semantic.Unify.Type (Box (..), Logical (..))
import Semantic.Unify.Zonk (Zonk)

-- todo, this is O(n^2) due to STRefs not having an order
-- especially not a heterogeneous order

data Collected s scopes where
  Collect :: STRef s (Box s scopes) -> Collected s scopes
  Reach :: Collected s scopes -> Collected s (scope ':+ scopes)

instance Eq (Collected s scopes) where
  Collect left == Collect right = left == right
  Reach left == Reach right = left == right
  _ == _ = False

-- |
-- See rational of Zonker in `Zonk` module.
type Collector :: Region -> Region -> Kind.Type
data Collector s s' where
  Collector :: Mask -> Collector s s
  -- | Collect as well the types that stand for themselves alone: they are
  -- not made into variables, but an error that shows them has to name them.
  Naming :: Mask -> Collector s s

class (Zonk typef) => Generalizable typef where
  collect :: Collector s s' -> typef (Logical s scopes) scopes -> ST s [Collected s' scopes]

instance Generalizable TypeF where
  collect = \case
    Collector mask -> collecting mask False
    Naming mask -> collecting mask True

collecting :: Mask -> Bool -> TypeF (Logical s scopes) scopes -> ST s [Collected s scopes]
collecting mask naming = collect
    where
      collect :: TypeF (Logical s scope) scope -> ST s [Collected s scope]
      collect = \case
        Type.Logical (Box reference) ->
          readSTRef reference >>= \case
            Solved typex -> collect typex
            Unsolved {erasure}
              | Mask.valid mask erasure -> pure [Collect reference]
              | otherwise -> pure []
            Skolem {}
              | naming -> pure [Collect reference]
              | otherwise -> pure []
        Type.Logical (Shift logical) -> fmap Reach <$> collect (Type.Logical logical)
        Type.Variable {} -> pure []
        Type.Constructor {} -> pure []
        Type.Call function argument -> do
          function <- collect function
          argument <- collect argument
          pure (function ++ argument)
        Type.Function multiplicity argument result -> do
          multiplicity <- collect multiplicity
          argument <- collect argument
          result <- collect result
          pure $ multiplicity ++ argument ++ result
        Type.SchemeFunction multiplicity scheme result -> do
          multiplicity <- collect multiplicity
          scheme <- traverse (collect . Type.Logical) (Forall.logicals scheme)
          result <- collect result
          pure $ multiplicity ++ concat scheme ++ result
        Type.Quantified scheme -> concat <$> traverse (collect . Type.Logical) (Forall.logicals scheme)
        Type.Type universe -> do
          collect universe
        Type.Constraint -> pure []
        Type.Small representation -> collect representation
        Type.Large -> pure []
        Type.Universe -> pure []
        Type.Levity -> pure []
        Type.Multiplicity -> pure []
        Type.Region -> pure []
        Type.Representation -> pure []
