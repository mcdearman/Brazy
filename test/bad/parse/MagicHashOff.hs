-- Without MagicHash, Int# is the type Int with the operator # after it.
module MagicHashOff where

import GHC.Exts

x :: Int#
x = 1#
