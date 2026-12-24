module Main where

-- With permissive updates (on by default), an update ignores the fields that
-- the value's constructor does not have, instead of being bottom.
data X = A { x :: Int } | B { y :: Char }
  deriving (Show)

-- Both constructors have this field, and only the second has the other.
data Shape = Circle { name :: String } | Square { name :: String, side :: Int }
  deriving (Show)

main :: IO ()
main = do
  let base = A { x = 1 }
  print (base { y = 'a' })
  print ((B { y = 'b' }) { y = 'c' })
  print ((B { y = 'b' }) { x = 2 })
  print (map (\s -> s { side = 3 }) [Circle { name = "c" }, Square { name = "s", side = 1 }])
  print (map (\s -> s { name = "n", side = 4 }) [Circle { name = "c" }, Square { name = "s", side = 1 }])
