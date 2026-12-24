{-# LANGUAGE LinearTypes #-}
-- Linear functions, a %1 -> b, are checked to use each linear parameter
-- exactly once, and are compiled as any other function is.
module Main where

data Pair a b = Pair a b

swap :: Pair a b %1 -> Pair b a
swap (Pair x y) = Pair y x

identity :: a %1 -> a
identity x = x

-- Each branch uses the parameter once.
choose :: Bool -> a %1 -> a %1 -> Pair a a
choose True x y = Pair x y
choose False x y = Pair y x

-- A case takes a linear value apart, and what it names is linear too.
first :: (a, ()) %1 -> a
first p = case p of
  (x, ()) -> x

-- A linear parameter may be given to a linear function of the module.
twice :: Pair a b %1 -> Pair a b
twice p = swap (swap p)

-- A parameter that is a linear function may be given what is linear.
apply :: (a %1 -> b) -> a %1 -> b
apply f x = f x

-- A local function with a linear signature is checked too.
outer :: Int -> Pair Int Int
outer n = inner n
  where
    inner :: Int %1 -> Pair Int Int
    inner m = Pair m 0

-- A conditional uses the parameter once in each branch.
pick :: Bool -> [a] %1 -> [a]
pick b xs = if b then xs else identity xs

-- Constructors and lists are linear in what they hold.
wrap :: a %1 -> [Maybe a]
wrap x = [Just x]

consed :: a %1 -> [a] %1 -> [a]
consed x xs = x : xs

-- Each guarded branch uses the parameter once, and the guards do not.
guarded :: Int -> a %1 -> Pair Int a
guarded n x
  | n > 0 = Pair 1 x
  | otherwise = Pair 0 x

main :: IO ()
main = do
  let Pair a b = swap (Pair 1 'c')
  print (a, b)
  print (identity "linear", first (5 :: Int, ()))
  case choose False 'x' 'y' of
    Pair c d -> print [c, d]
  case twice (Pair True "t") of
    Pair e f -> print (e, f)
  print (apply identity (3 :: Int))
  case outer 7 of
    Pair g h -> print (g, h)
  print (pick True [1, 2 :: Int], pick False "ab")
  print (wrap 'w', consed 1 [2, 3 :: Int])
  case guarded 5 "g" of
    Pair i j -> print (i, j)
