-- |
-- A definition may bind parameters past a forall to the right of an arrow
-- in its type, in a clause or in a lambda, as GHC allows: the forall's
-- variables are rigid there and what it requires is given. Every clause but
-- the last is one whose patterns past the forall cannot fail.
module Main where

-- A clause with a parameter past the forall, and what it requires used.
shown :: Int -> forall a. Show a => a -> String
shown n x = show n ++ show x

-- Two foralls, one after the other, with a where that uses every
-- parameter.
pair :: Int -> forall a. a -> forall b. Show b => b -> (Int, a, String)
pair n x y = (total, x, text)
  where
    total = n + 1
    text = show y

-- Clauses that differ in a pattern before the forall, the last of them with
-- guards.
pick :: Bool -> forall a. Eq a => a -> [a] -> Int
pick True x ys = length (filter (== x) ys)
pick False x ys
  | null ys = 3
  | x == head ys = 1
  | otherwise = 2

-- The same through a lambda.
viaLambda :: Int -> forall a. Show a => a -> String
viaLambda = \n x -> show (n * 2) ++ show x

-- A lazy pattern past the forall in a clause that is not the last.
lazily :: Int -> forall a. (a, a) -> a
lazily 0 ~(x, _) = x
lazily _ (_, y) = y

main :: IO ()
main = do
  putStrLn (shown 3 'q')
  putStrLn (shown 4 (5 :: Int))
  print (pair 1 True 'c')
  print (pick True 'a' "banana", pick True 'n' "banana")
  print (pick False 'x' "xy", pick False 'x' "yx")
  print (pick False 'x' "")
  putStrLn (viaLambda 5 [True])
  print (lazily 0 (1 :: Int, 2), lazily 1 ('a', 'b'))
