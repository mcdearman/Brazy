-- |
-- The kind of regions, the @s@ of @ST s a@, for the compiler that GHC
-- builds. In GHC the state of an action is of kind 'Type', so that is what
-- a region is here. A compiler made by Hazy has the module of this name in
-- @base@, where a region is of a kind of its own: this is what lets the
-- compiler's own kind signatures say @Region@ and be read by both.
module Data.Kind.Region (Region) where

import Data.Kind (Type)

type Region = Type
