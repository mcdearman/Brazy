-- |
-- Functions of type @!a -> b@: whoever calls one evaluates what it is given
-- first, so a strict function given a value in weak head normal form, such
-- as @Just undefined@, does no more than that.
module Main where

force :: !a -> ()
force _ = ()

add :: !Int -> !Int -> Int
add x y = x + y

strictLambda :: !Int -> Int
strictLambda = \x -> x + 1

apply :: (!a -> b) -> a -> b
apply f x = f x

lazyConstant :: Int -> Int
lazyConstant _ = 1

main :: IO ()
main = do
  print (lazyConstant undefined)
  print (map (\x -> add 1 x) [1, 2, 3])
  print (force (Just undefined))
  print (strictLambda 41)
  print (apply strictLambda 1)
  print (apply force [undefined])
  print (let g :: !Bool -> Int; g b = if b then 1 else 0 in g True + g False)
