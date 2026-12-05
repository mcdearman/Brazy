module Data.Either
  ( Either (..),
    either,
    lefts,
    rights,
    isLeft,
    isRight,
    fromLeft,
    fromRight,
    partitionEithers,
  )
where

import Control.Monad (ap, liftM)
import Data.Foldable (toList)

data Either a b = Left a | Right b

instance (Eq a, Eq b) => Eq (Either a b) where
  Left a == Left b = a == b
  Right a == Right b = a == b
  _ == _ = False

instance (Ord a, Ord b) => Ord (Either a b) where
  Left a `compare` Left b = a `compare` b
  Left _ `compare` Right _ = LT
  Right _ `compare` Left _ = GT
  Right a `compare` Right b = a `compare` b

instance (Show a, Show b) => Show (Either a b) where
  showsPrec d = \case
    Left a -> showParen (d > 10) $ showString "Left " . showsPrec 11 a
    Right b -> showParen (d > 10) $ showString "Right " . showsPrec 11 b

instance (Read a, Read b) => Read (Either a b) where
  readsPrec d = readParen (d > 10) $ \string -> do
    (either, string) <- lex string
    case either of
      "Left" -> do
        (value, string) <- readsPrec 11 string
        [(Left value, string)]
      "Right" -> do
        (value, string) <- readsPrec 11 string
        [(Right value, string)]
      _ -> []

instance Functor (Either a) where
  fmap = liftM

instance Applicative (Either a) where
  pure = Right
  (<*>) = ap

instance Monad (Either a) where
  Left a >>= _ = Left a
  Right a >>= f = f a

-- The first that is a Right, or the last.
instance Semigroup (Either a b) where
  Left _ <> b = b
  a <> _ = a

instance Foldable (Either a) where
  foldr f z = foldr f z . toList
  toList = \case
    Left {} -> []
    Right x -> [x]

instance Traversable (Either a) where
  traverse f = \case
    Left a -> pure (Left a)
    Right a -> Right <$> f a

either :: (a -> c) -> (b -> c) -> Either a b -> c
either f g (Left x) = f x
either f g (Right y) = g y

lefts :: [Either a b] -> [a]
lefts xs = [a | Left a <- xs]

rights :: [Either a b] -> [b]
rights xs = [b | Right b <- xs]

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

isRight :: Either a b -> Bool
isRight (Left _) = False
isRight (Right _) = True

fromLeft :: a -> Either a b -> a
fromLeft _ (Left a) = a
fromLeft a _ = a

fromRight :: b -> Either a b -> b
fromRight _ (Right b) = b
fromRight b _ = b

partitionEithers :: [Either a b] -> ([a], [b])
partitionEithers = foldr (either left right) ([], [])
  where
    left a ~(l, r) = (a : l, r)
    right a ~(l, r) = (l, a : r)
