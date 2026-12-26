-- Regions with memory of their own: the places made in one are given back
-- together when it ends, and are not reference counted.
module Main where

import Control.Monad.ST
import Control.Monad.ST.Region
import Prelude hiding (read)

-- A sum kept in a place of a region's own memory.
total :: Int -> ST s Int
total n =
  arena
    ( \memory -> do
        p <- allocate memory 0
        let loop i = if i > n then pure () else modify p (+ i) >> loop (i + 1)
        loop 1
        read p
    )

-- Places that refer to each other: a ring, which counting could never give
-- back, but the region's end does.
data Node r = Node Int (Pointer r (Maybe (Node r)))

ring :: Int -> ST s Int
ring n =
  arena
    ( \memory -> do
        first <- allocate memory Nothing
        let build i previous
              | i > n = pure previous
              | otherwise = do
                  next <- allocate memory (Just (Node i previous))
                  build (i + 1) next
        lastPlace <- build 1 first
        write first (Just (Node 0 lastPlace))
        let walk 0 _ acc = pure acc
            walk k place acc = do
              held <- read place
              case held of
                Just (Node value next) -> walk (k - 1 :: Int) next (acc + value)
                Nothing -> pure acc
        walk (n + 1) lastPlace 0
    )

-- Regions inside regions, each with memory of its own, and a place of the
-- outer one written from the inner one.
nested :: ST s Int
nested =
  arena
    ( \outer -> do
        p <- allocate outer (1 :: Int)
        arena (\inner -> do q <- allocate inner 10; v <- read q; modify p (+ v))
        arena (\inner -> do q <- allocate inner 100; v <- read q; modify p (+ v))
        read p
    )

-- A place of the outer region made from the inner one is the outer
-- region's, and is given back when the outer one ends.
outward :: ST s Int
outward =
  arena
    ( \outer -> do
        p <- arena (\_ -> allocate outer (5 :: Int))
        modify p (* 2)
        read p
    )

-- A value that holds a place, which nothing can read once the region has
-- ended, may be given out of it and given up.
held :: ST s Int
held = arena (\memory -> do p <- allocate memory 'x'; pure (fst (7, p)))

-- A value read out of a place lives on after the region ends.
kept :: ST s [Int]
kept = arena (\memory -> do p <- allocate memory [1, 2, 3]; read p)

main :: IO ()
main = do
  print (runST (total 100))
  print (runST (ring 10))
  print (runST nested)
  print (runST kept)
  print (runST (mapM total [1 .. 5]))
  print (runST outward)
  print (runST held)
