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
-- the state of 'runST' cannot leave it. 'Pointer' is the compiler's own
-- type, as the ST arrow @a -[s]> b@ is, and two pointers are equal if they
-- are the one place.
--
-- A pointer made with 'new' is reference counted, as everything else is.
-- One made with 'allocate' is a place in the memory of a region that
-- 'arena' began, and all of that memory is given back together when the
-- region ends: the types say that nothing touches a place of the region
-- after that, so it is not counted.
module Control.Monad.ST.Region
  ( type (\/),
    type (/\),
    type (<+>),
    Not,
    Nowhere,
    Everywhere,
    Pointer,
    region,
    Arena,
    arena,
    allocate,
    new,
    read,
    write,
    modify,
  )
where

import Hazy (primPointerNew, primPointerRead, primPointerWrite, primRegionBegin, primRegionEnd, primRegionPlace)
import {-# BUILTIN #-} Hazy.Builtin
import Prelude hiding (read)

-- | Run an action in a new region @r@, inside the region @s@ of the action
-- that runs it: the action may touch both. Nothing of @r@ can be part of
-- what it gives.
region :: (forall r. ST (r \/ s) a) -> ST s a
region action = action

-- | The memory of a region that 'arena' began.
newtype Arena r = Arena Int

-- | Run an action in a new region @r@ with memory of its own, inside the
-- region @s@ of the action that runs it, as 'region' does. The places made
-- in it with 'allocate' are given back together when the action is over,
-- and are not reference counted: nothing of @r@ can be part of what the
-- action gives, so nothing can touch them after that. If the action
-- throws, the region never ends, and its places are kept.
arena :: (forall r. Arena r -> ST (r \/ s) a) -> ST s a
arena action = do
  number <- primRegionBegin
  result <- action (Arena number)
  primRegionEnd number
  pure result

-- | A new place in the memory of a region, holding a value.
allocate :: Arena r -> a -> ST (r \/ s) (Pointer r a)
allocate (Arena number) = primRegionPlace number

-- | A new place, holding a value, in the whole region of the action that
-- makes it. That region is bound by 'runST', 'region' or 'arena', so a place
-- cannot leave it. Were the place of any region @r@ of the action's, it
-- could be of @Nowhere@, which every action may touch, and so be read in
-- one 'runST' and written in another.
new :: a -> ST s (Pointer s a)
new = primPointerNew

read :: Pointer r a -> ST (r \/ s) a
read = primPointerRead

write :: Pointer r a -> a -> ST (r \/ s) ()
write = primPointerWrite

modify :: Pointer r a -> (a -> a) -> ST (r \/ s) ()
modify pointer f = do
  value <- read pointer
  write pointer (f value)
