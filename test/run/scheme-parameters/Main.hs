{-# LANGUAGE SchemeParameters #-}
-- |
-- Parameters named in a signature's context, as Freddy proposed: they are
-- given all at once, as the first arguments, and bound by name in the
-- definition.
module Main where

-- Freddy's example: the parameters are named in the scheme, and the
-- definition uses them by name.
f :: forall a. (Num a, x :: a, y :: a). a
f = x + y

-- Each parameter is given as its scheme says: evaluated, or polymorphic.
g :: (n :: !Int, h :: forall b. b -> b). (Int, Bool)
g = (h n, h True)

-- Named parameters come before those the definition is written with.
scale :: (factor :: Int). Int -> Int
scale z = factor * z

-- The context may end with => as well.
greet :: (name :: String) => String
greet = "hello " ++ name

-- In a class, a default definition binds the parameters by name too. An
-- instance does not say the signature again, so it takes them as it takes
-- any parameter.
class Shape s where
  area :: (shape :: s, unit :: Int). Int
  area = unit * corners shape
  corners :: s -> Int

data Square = Square

data Triangle = Triangle

instance Shape Square where
  corners _ = 4

instance Shape Triangle where
  area _ unit = unit
  corners _ = 3

-- An operator may name its parameters too.
(+++) :: (separator :: String). String -> String -> String
left +++ right = left ++ separator ++ right

main :: IO ()
main = do
  print (f 1 2 :: Int, f 1.5 2 :: Double)
  print (g 3 id)
  print (map (scale 10) [1, 2, 3])
  putStrLn (greet "freddy")
  print (let k :: (m :: Int). Int; k = m + 1 in k 41)
  print (area Square 10, area Triangle 10)
  putStrLn ((+++) ", " "left" "right")
