module Main where

-- A branch whose constructor cannot have made what is matched is never
-- reached. It is taken, and warned of, as GHC warns of it: each branch
-- marked "never" below is warned of, and nothing else is.

data Expression a where
  Number :: Int -> Expression Int
  Truth :: Bool -> Expression Bool
  Both :: Expression a -> Expression b -> Expression (a, b)

-- A function's equations.
number :: Expression Int -> Int
number (Number n) = n
number (Truth _) = 0 -- never

-- A case.
truth :: Expression Bool -> Bool
truth e = case e of
  Truth b -> b
  Number _ -> False -- never

-- Inside another pattern.
first :: Expression (Int, Bool) -> Int
first (Both (Number n) _) = n
first (Both (Truth _) _) = 1 -- never

-- Every branch can be reached where nothing is known of the type.
size :: Expression a -> Int
size (Number _) = 1
size (Truth _) = 1
size (Both a b) = size a + size b

-- A signature whose context cannot hold can never be used.
never :: (Int ~ Bool) => Int -> Int -- never
never x = x

main :: IO ()
main = do
  print (number (Number 3))
  print (truth (Truth True))
  print (first (Both (Number 4) (Truth False)))
  print (size (Both (Number 1) (Both (Truth True) (Number 2))))
