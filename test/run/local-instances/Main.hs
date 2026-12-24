{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import System.IO.Unsafe (unsafePerformIO)

-- The example from Hazy's README: two local instances that use each other
-- and a variable of the function they are in.
sortBy :: forall a. (a -> a -> Ordering) -> [a] -> [a]
sortBy by = map runBy . sort . map By
  where
    import Data.List (sort)
    newtype By = By {runBy :: a}
    instance Eq By where
      a == b
        | EQ <- compare a b = True
        | otherwise = False
    instance Ord By where
      compare (By a) (By b) = by a b

-- How many times a local instance's factor has been worked out.
built :: IORef Int
built = unsafePerformIO (newIORef 0)

newtype Box a = Box Int

-- A local instance whose method uses the instance. It is built once each
-- time scaled is called, so its factor is worked out once for each call
-- and not once for each number.
scaled :: Int -> [Int] -> [Int]
scaled k = map (scale . Item)
  where
    class Scale a where
      factor :: Box a
      scale :: a -> Int
    data Item = Item Int
    instance Scale Item where
      factor = Box (unsafePerformIO (modifyIORef built (+ 1) >> pure k))
      scale (Item x) = case factor :: Box Item of
        Box f -> f * x

-- A local instance whose method calls itself through the instance, on a
-- type of its own.
depth :: Int -> [Int] -> String
depth width numbers = shows (foldr Node Leaf numbers) ""
  where
    data List = Leaf | Node Int List
    instance Show List where
      showsPrec _ Leaf = showString "."
      showsPrec _ (Node n rest) = shows (n * width) . showChar ' ' . shows rest

main :: IO ()
main = do
  print (sortBy (flip compare) [3, 1, 2 :: Int])
  print (sortBy compare "local")
  print (scaled 2 [1, 2, 3, 4, 5])
  print (scaled 3 [1, 2, 3, 4, 5])
  readIORef built >>= print
  putStrLn (depth 10 [1, 2, 3])
