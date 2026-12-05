-- |
-- Actions on the world outside a program. In Brazy 'IO' and its instances
-- are builtin; this is where the action an 'IO' is can be had.
module Hazy.IO
  ( IO (..),
    runIO,
  )
where

import Control.Monad.ST (RealWorld, ST)
import {-# BUILTIN #-} Hazy.Builtin

-- What an action does, as an action of the state of the world.
runIO :: IO a -> ST RealWorld a
runIO (IO action) = action
