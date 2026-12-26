-- A program that reads a place of a region after the region has ended,
-- which only an unsafe function can do: the read is put off until its
-- value is wanted, outside the region. The AxCut machine stops it.
module Main where

import Control.Monad.ST
import Control.Monad.ST.Region
import Control.Monad.ST.Unsafe (unsafeInterleaveST)
import Prelude hiding (read)

late :: ST s Int
late = arena (\memory -> do p <- allocate memory 1; unsafeInterleaveST (read p))

main :: IO ()
main = print (runST late)
