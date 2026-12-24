-- |
-- An argument whose scheme requires something is given by name: as a
-- function of the evidence for what it requires, which is run wherever it
-- is used. An argument of a plain type is given by need, and is evaluated
-- once however often it is used.
module Main where

import Debug.Trace (trace)

byName :: (forall a. Num a => a) -> (Int, Double)
byName n = (n + n, n)

byNeed :: Int -> Int
byNeed n = n + n

counted :: (Num a) => a
counted = trace "evaluated by name" 3

showBoth :: (forall a. (Show a) => a -> String) -> String
showBoth f = f (1 :: Int) ++ " " ++ f True

class Container f where
  empty :: f a

instance Container [] where
  empty = []

instance Container Maybe where
  empty = Nothing

-- What is required is of a type constructor.
empties :: (forall f a. (Container f) => f a) -> ([Int], Maybe Bool)
empties e = (e, e)

main :: IO ()
main = do
  print (byName 2)
  print (byName counted)
  print (byNeed (trace "evaluated by need" 3))
  putStrLn (showBoth show)
  putStrLn (showBoth (\x -> show x ++ "!"))
  print (empties empty)
