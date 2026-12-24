-- Fields whose types have a forall of their own: taken apart inside, taken
-- out by a selector with the evidence they need, and bound by a pattern
-- binding.
module Main where

data Shapes = Shapes (forall a. Maybe [a]) Int

data Pair = Pair !(forall a. (Maybe a, [a]))

data Shower = Shower
  { shown :: forall a. Show a => a -> String,
    count :: Int
  }

newtype Equal = Equal {same :: forall a. (Show a, Eq a) => a -> a -> String}

data Twice = Twice (forall a. a -> a) Int

describe :: Shapes -> String
describe (Shapes (Just []) n) = "empty " ++ show n
describe (Shapes (Just _) n) = "full " ++ show n
describe (Shapes Nothing n) = "none " ++ show n

size :: Pair -> Int
size (Pair (Nothing, xs)) = length (xs :: [Char])
size (Pair (Just _, _)) = -1

main :: IO ()
main = do
  putStrLn (describe (Shapes (Just []) 1))
  putStrLn (describe (Shapes Nothing 2))
  print (size (Pair (Nothing, [])))
  let shower = Shower {shown = \x -> "<" ++ show x ++ ">", count = 3}
  putStrLn (shown shower (1 :: Int) ++ shown shower True ++ shown shower 'c')
  putStrLn (concatMap (shown shower) [count shower, 4])
  let equal = Equal (\a b -> if a == b then show a else show b)
  putStrLn (same equal 'x' 'x' ++ " " ++ same equal (1 :: Int) 2)
  let Twice f n = Twice id 5
  print (f n, f 'c')
  print (g 3)
  where
    Twice h _ = Twice id 0
    g x = h (x :: Int)
