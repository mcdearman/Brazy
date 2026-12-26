module Main where

import Tagged (Tagged (..), retag, untag)

-- A context may say that two types are the same. Where the function is
-- used, the two are made the same, as anything else that has to be the same
-- is. Where it is defined, they are known to be the same, as they are in a
-- branch of a match on a constructor of a type declared with where.

increment :: (a ~ Int) => a -> Int
increment x = x + 1

-- Two variables.
same :: (a ~ b) => a -> b
same x = x

-- A type made of variables, on either side.
wrap :: (Maybe a ~ b) => a -> b
wrap = Just

inside :: ([a] ~ [Int]) => a -> Int
inside x = x * 2

-- What a class asks of a variable is asked of the type it is the same as.
shown :: (a ~ Bool) => a -> String
shown = show

-- With a class required as well, of the other side.
described :: (Show b, a ~ b) => a -> String
described x = "<" ++ show x ++ ">"

-- Of a type that takes arguments.
total :: (m ~ Maybe) => m Int -> Int
total (Just n) = n
total Nothing = 0

-- Together with what a match on a constructor tells.
data Expression a where
  Number :: Int -> Expression Int
  Truth :: Bool -> Expression Bool

evaluate :: (a ~ Int) => Expression a -> a
evaluate (Number n) = n + 1

-- A use of one inside another, where what is wanted is known.
twice :: (a ~ Int) => a -> Int
twice x = increment x + increment x

-- In the signature of a class's method. The class's parameter is said to be
-- a type only where the method is used.
class Collection c where
  summed :: (c ~ [Int]) => c -> Int
  size :: c -> Int

instance Collection [a] where
  summed xs = sum xs
  size = length

-- In the context of an instance, on either side and of any types.
class Combine f where
  combined :: f -> Int

data Box a = Box a a

instance ([a] ~ [Int]) => Combine (Box a) where
  combined (Box x y) = x + y

data Pair a b = Pair a b

instance (a ~ b, Show a) => Show (Pair a b) where
  show (Pair x y) = show [x, y]

-- In a scheme of an argument, and of a field.
withNumber :: (forall a. (a ~ Int) => a -> a) -> Int
withNumber f = f 20

newtype Numeric = Numeric (forall a. (a ~ Int) => a -> a)

applied :: Numeric -> Int
applied (Numeric f) = f 7

main :: IO ()
main = do
  print (increment 2)
  print (same 'x')
  print (wrap True)
  print (inside 4)
  putStrLn (shown False)
  putStrLn (described 'q')
  print (total (Just 7), total Nothing)
  print (evaluate (Number 5))
  print (twice 10)
  print (summed [1, 2, 3], size "abcd")
  print (combined (Box 4 5))
  print (Pair 'a' 'b')
  print (withNumber (+ 1), withNumber id)
  print (applied (Numeric (* 3)))
  -- An annotation, and a local signature.
  print ((id :: (a ~ Int) => a -> a) 3)
  let next :: (b ~ Char) => b -> b
      next c = succ c
  print (next 'a')
  -- From another module.
  print (untag (retag (Tagged 'z' :: Tagged Int Char)))
