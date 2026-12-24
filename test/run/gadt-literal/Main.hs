module Main where

-- What a constructor requires is known in the patterns for what it holds,
-- and in the patterns beside it that come after it, so a number matched
-- there may use it.

data Number a where
  Number :: (Eq a, Num a) => a -> Number a

zero :: Number a -> Bool
zero (Number 0) = True
zero _ = False

-- Beside it, after it.
paired :: (Number a, a) -> String
paired (Number _, 0) = "zero"
paired (Number _, 1) = "one"
paired _ = "more"

-- What the class requires in turn: a number that is integral is a number
-- that may be compared.
data Whole where
  Whole :: (Integral a) => a -> [a] -> Whole

small :: Whole -> Int
small (Whole 1 [2, 3]) = 1
small (Whole _ (0 : _)) = 2
small (Whole n _) = fromIntegral n

-- With names for what is held, and with a fraction.
data Measure where
  Measure :: (RealFrac a, Show a) => {amount :: a, unit :: String} -> Measure

describe :: Measure -> String
describe Measure {unit = "m", amount = 0.5} = "half a metre"
describe Measure {amount = 0.5, unit} = "half a " ++ unit
describe Measure {amount, unit} = show amount ++ " " ++ unit

-- Deeper: the evidence is held further out than the number.
data Box a where
  Box :: (Eq a, Num a) => Maybe (a, a) -> Box a

origin :: Box a -> Bool
origin (Box (Just (0, 0))) = True
origin _ = False

-- In a case, a lambda and a do block.
both :: [Number Int] -> [Bool]
both numbers =
  [ case number of
      Number 0 -> True
      Number _ -> False
    | number <- numbers
  ]

main :: IO ()
main = do
  print (zero (Number (0 :: Int)), zero (Number (1.5 :: Double)))
  putStrLn (unwords [paired (Number (0 :: Integer), 0), paired (Number (2 :: Int), 1), paired (Number (1 :: Int), 5)])
  print (small (Whole (1 :: Int) [2, 3]), small (Whole (7 :: Integer) [0]), small (Whole (5 :: Int) []))
  putStrLn (describe (Measure (0.5 :: Double) "m") ++ ", " ++ describe (Measure (0.5 :: Float) "cup") ++ ", " ++ describe (Measure (2 :: Double) "kg"))
  print (origin (Box (Just (0 :: Int, 0))), origin (Box (Just (0 :: Double, 1))), origin (Box (Nothing :: Maybe (Int, Int))))
  print (both [Number 0, Number 3], (\(Number n) -> n == 0) (Number (0 :: Int)))
  Number m <- pure (Number (4 :: Int))
  print (m + 1)
