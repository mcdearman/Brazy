-- A definition in a class's default whose levity is the class's variable
-- follows the rules of a strict one, as it may be one: z = z is refused.
module Main where

import Data.Kind (Lazy)

class L s where
  a :: ~!s Int -> Int
  a x =
    let y :: ~!s Int
        y = x
        z :: ~!s Int
        z = z
     in y

instance L Lazy

main :: IO ()
main = print (1 :: Int)
