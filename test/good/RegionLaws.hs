-- The laws of a Boolean algebra hold of regions written with Nowhere
-- (false), Everywhere (true), Not and the operators: each function here
-- gives back what it is given, so the checker has to find its two regions
-- the same.
module RegionLaws where

import Control.Monad.ST
import Control.Monad.ST.Region

-- A region and everything that is not in it have nothing in common.
contradiction :: ST (r /\ Not r) a -> ST Nowhere a
contradiction action = action

-- Between them, a region and everything that is not in it are everything.
excludedMiddle :: ST (r \/ Not r) a -> ST Everywhere a
excludedMiddle action = action

doubleNegation :: ST (Not (Not r)) a -> ST r a
doubleNegation action = action

deMorganJoin :: ST (Not (r \/ s)) a -> ST (Not r /\ Not s) a
deMorganJoin action = action

deMorganMeet :: ST (Not (r /\ s)) a -> ST (Not r \/ Not s) a
deMorganMeet action = action

-- Nowhere and Everywhere are each other's negations, and are the units of
-- or and and.
negations :: ST (Not Nowhere) a -> ST Everywhere a
negations action = action

units :: ST (r \/ Nowhere) a -> ST (r /\ Everywhere) a
units action = action

-- Exclusive or is what is in one and not the other, and not is exclusive or
-- with everything.
exclusive :: ST (r <+> s) a -> ST (r /\ Not s \/ Not r /\ s) a
exclusive action = action

complement :: ST (r <+> Everywhere) a -> ST (Not r) a
complement action = action

-- The operators bind as their fixities say: and more tightly than or and
-- exclusive or, which are to the right.
fixity :: ST (r \/ s /\ t <+> u) a -> ST (r \/ ((s /\ t) <+> u)) a
fixity action = action

-- An action that may touch a pointer's region and anything outside it may
-- touch anything.
reads :: Pointer r b -> ST (r \/ Not r) a -> ST s a -> ST Everywhere a
reads _ action _ = action
