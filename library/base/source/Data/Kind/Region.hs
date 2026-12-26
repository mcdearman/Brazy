-- |
-- The kind of regions, the @s@ of @ST s a@, by a name that the compiler that
-- GHC builds has too: there it is 'Data.Kind.Type', since GHC has no kind
-- of regions. A program that is compiled by both, as Hazy itself is, says
-- @Region@ in a kind signature by way of this module.
module Data.Kind.Region (Region) where

import Data.Kind (Region)
