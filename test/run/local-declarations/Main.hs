module Main where

-- A where may hold imports, data types and instances. Here the order to sort
-- by is given as an argument, and a local instance of Ord uses it.
sortBy :: forall a. (a -> a -> Ordering) -> [a] -> [a]
sortBy by = map runBy . sort . map By where
  import Data.List (sort)
  newtype By = By { runBy :: a }
  instance Eq By where
    a == b
      | EQ <- compare a b = True
      | otherwise = False
  instance Ord By where
    compare (By a) (By b) = by a b

-- A let may hold them too, and a class of its own.
describe :: Int -> [String]
describe n =
  let
    import Data.Char (toUpper)
    data Size = Small | Large
    class Named t where
      named :: t -> String
    instance Named Size where
      named Small = "small"
      named Large = "large"
    instance Named Bool where
      named b = if b then "even" else "odd"
    size = if n < 10 then Small else Large
  in [map toUpper (named size), named (even n)]

main :: IO ()
main = do
  print (sortBy compare [3, 1, 2 :: Int])
  print (sortBy (flip compare) [3, 1, 2 :: Int])
  print (sortBy (\a b -> compare (snd a) (snd b)) [(1 :: Int, 'c'), (2, 'a'), (3, 'b')])
  print (describe 4, describe 15)
