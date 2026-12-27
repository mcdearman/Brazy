module Main where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

-- A new place is of the whole region of the action that makes it, which
-- runST binds, so it cannot be a place of Nowhere that every runST could
-- read and write.
leak :: Pointer Nowhere Int
leak = runST (new 1)

main :: IO ()
main = print (runST (read leak))
