module Main where

import Data.Ix (Ix (inRange, index, range))

-- Instances derived for types with a constructor that requires a class.
-- Code that makes a value with such a constructor gives it the evidence the
-- instance has: an instance from a deriving clause requires what the
-- constructor requires, and one written on its own line has to say so.
-- A value made by derived code holds that evidence, and a match on it can
-- use it.

data Item a where
  Item :: (Show a) => a -> Item a
  deriving (Show, Read, Bounded)

shown :: Item a -> String
shown (Item a) = show a

-- Constructors that hold nothing, one of which requires a class.
data Switch a where
  On :: (Show a) => Switch a
  Off :: Switch a

deriving instance (Show a) => Enum (Switch a)

deriving instance (Show a) => Bounded (Switch a)

describe :: a -> Switch a -> String
describe a On = "on " ++ show a
describe _ Off = "off"

-- One constructor of a few things, for Ix.
data Point a where
  Point :: (Show a) => a -> a -> Point a

deriving instance (Show a, Ord a) => Eq (Point a)

deriving instance (Show a, Ord a) => Ord (Point a)

deriving instance (Show a, Ix a) => Ix (Point a)

coordinates :: Point a -> String
coordinates (Point x y) = show (x, y)

-- What the constructor requires is of a parameter that is not the last, so
-- Functor and Traversable make it again with the instance's evidence.
data Keyed k a where
  Keyed :: (Ord k) => k -> a -> Keyed k a
  deriving (Functor, Foldable, Traversable)

before :: Keyed k a -> k -> Bool
before (Keyed k _) other = k < other

-- Foldable makes nothing, so what the constructor requires may be of a type
-- it hides.
data Labelled a where
  Labelled :: (Show l) => l -> a -> a -> Labelled a
  deriving (Foldable)

main :: IO ()
main = do
  let item = read "Item 5" :: Item Int
  print item
  putStrLn (shown item)
  putStrLn (shown (minBound :: Item Bool))
  print (map (describe 'x') [minBound .. maxBound])
  putStrLn (describe True (toEnum 0))
  print (map fromEnum [On :: Switch Int, Off])
  print (map coordinates (range (Point 0 0, Point 1 (2 :: Int))))
  print (index (Point 0 0, Point 2 (2 :: Int)) (Point 1 1), inRange (Point 0 0, Point 1 (1 :: Int)) (Point 2 0))
  let keyed = fmap (* 2) (Keyed 'm' (21 :: Int))
  print (sum keyed, before keyed 'z', before keyed 'a')
  traversed <- traverse (\x -> print x >> pure (x + 1)) keyed
  print (sum traversed, before traversed 'n')
  print (sum (Labelled "label" 3 (4 :: Int)), length (Labelled () 'a' 'b'))
