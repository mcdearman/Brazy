module Main where
import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

deep :: ST s Int
deep = region (do
  p <- new 1
  region (do
    q <- new 2
    region (do
      a <- read p
      b <- read q
      r <- new 10
      c <- read r
      write p (a + b + c)))
  read p)

-- No signatures: the regions are worked out.
sumTo n = runST (do
  p <- new 0
  let go i = if i > n then read p else modify p (+ i) >> go (i + 1)
  region (go 1))

main :: IO ()
main = do
  print (runST deep)
  print (sumTo (10 :: Int))
  n <- stToIO (region (new 3 >>= \p -> modify p (* 2) >> read p))
  print n
