module Main where

-- A guard block may be written with `of` in place of `|`: its guards are
-- statements, one to a line, and the last line is the result.
addFail :: Maybe Int -> Maybe Int -> Int
addFail maybe1 maybe2
  of
    Just value1 <- maybe1
    Just value2 <- maybe2
    value1 + value2
  of
    0

-- The same with `|`, to compare.
addFail' :: Maybe Int -> Maybe Int -> Int
addFail' maybe1 maybe2
  | Just value1 <- maybe1
  , Just value2 <- maybe2
  = value1 + value2
  | otherwise = 0

-- Guards that are conditions, and a let among the statements.
classify :: Int -> String
classify n
  of
    n < 0
    "negative"
  of
    let half = n `div` 2
    half * 2 == n
    "even"
  of
    "odd"

-- A multiway if may use `of` too.
sign :: Int -> Int
sign n = if
  of
    n > 0
    1
  of
    n < 0
    -1
  of
    0

main :: IO ()
main = do
  let pairs = [(Just 2, Just 3), (Nothing, Just 1), (Just 4, Nothing)]
  print (map (uncurry addFail) pairs)
  print (map (uncurry addFail') pairs)
  print (map classify [-3, 4, 7])
  print (map sign [5, -5, 0])
