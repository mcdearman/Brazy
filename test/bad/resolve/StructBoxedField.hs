{-# LANGUAGE MagicHash, StructDeclarations #-}
module StructBoxedField where

import GHC.Exts

struct Named = Named Int# String
