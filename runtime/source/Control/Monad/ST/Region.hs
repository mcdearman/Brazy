-- |
-- Regions of state, worked out by Boolean unification.
--
-- The state @s@ of an @ST s a@ action is a region: the set of places that
-- the action may touch. A region may be made of others: @r \/ s@ is what
-- @r@ and @s@ have between them, and @r /\ s@ what they have in common. Two
-- regions are the same if they have the same places whatever the regions
-- that stand for themselves are, and the checker works out what it does not
-- know of a region so that they are. So an action of @ST (r \/ s)@ may be
-- run where the state is @r \/ s@, or @s \/ r@, or @r \/ s \/ t@: an action
-- that touches less may be run where more may be touched.
--
-- A region is a Boolean expression, and all of it can be written:
-- @Nowhere@ is the empty region (false), @Everywhere@ the whole one (true),
-- @Not r@ everything that is not in @r@, and @r <+> s@ what is in one of
-- @r@ and @s@ and not in the other (exclusive or). The checker shows the
-- regions it works out with these too, so that what it shows can be
-- written back in a signature.
--
-- 'region' runs an action in a new region inside the one around it, and a
-- 'Pointer' is a place in a region. A pointer cannot leave its region, as
-- the state of 'runST' cannot leave it. A pointer is reference counted, as
-- everything else is, for now.
module Control.Monad.ST.Region
  ( type (\/),
    type (/\),
    type (<+>),
    Not,
    Nowhere,
    Everywhere,
    Pointer,
    region,
    new,
    read,
    write,
    modify,
  )
where

import Hazy (primNewRef, primReadRef, primSameRef, primWriteRef)
import {-# BUILTIN #-} Hazy.Builtin
import Prelude hiding (read)

-- A place that holds a value, in a region. It is the runtime's, and has
-- nothing that can be matched.
data Pointer r a

-- Two are equal if they are the one place.
instance Eq (Pointer r a) where
  a == b = primSameRef a b

-- | Run an action in a new region @r@, inside the region @s@ of the action
-- that runs it: the action may touch both. Nothing of @r@ can be part of
-- what it gives.
region :: (forall r. ST (r \/ s) a) -> ST s a
region action = action

-- | A new place in a region, holding a value.
new :: a -> ST (r \/ s) (Pointer r a)
new = primNewRef

read :: Pointer r a -> ST (r \/ s) a
read = primReadRef

write :: Pointer r a -> a -> ST (r \/ s) ()
write = primWriteRef

modify :: Pointer r a -> (a -> a) -> ST (r \/ s) ()
modify pointer f = do
  value <- read pointer
  write pointer (f value)
