{-# LANGUAGE MagicHash, StructDeclarations #-}
module StructRawArgument where

import GHC.Exts

-- A struct is boxed, and a variable of one is a Type, as data's is. The
-- struct may hold an Int# as its bits, but only in a field that says so.
struct Box a = Box {held :: a}

numbers :: Box Int#
numbers = Box 3#
