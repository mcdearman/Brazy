module Data.Maybe
  ( Maybe (..),
    maybe,
    isJust,
    isNothing,
    fromJust,
    fromMaybe,
    listToMaybe,
    maybeToList,
    catMaybes,
    mapMaybe,
  )
where

import Control.Monad (ap)
import Data.Foldable (toList)

data Maybe a = Nothing | Just a

instance (Eq a) => Eq (Maybe a) where
  Nothing == Nothing = True
  Just a == Just b = a == b
  _ == _ = False

instance (Ord a) => Ord (Maybe a) where
  Nothing `compare` Nothing = EQ
  Nothing `compare` Just _ = LT
  Just _ `compare` Nothing = GT
  Just a `compare` Just b = a `compare` b

instance (Show a) => Show (Maybe a) where
  showsPrec d = \case
    Nothing -> showString "Nothing"
    Just x -> showParen (d > 10) $ showString "Just " . showsPrec 11 x

instance (Read a) => Read (Maybe a) where
  readsPrec d string = readParen False nothing string ++ readParen (d > 10) just string
    where
      nothing string = do
        ("Nothing", string) <- lex string
        [(Nothing, string)]
      just string = do
        ("Just", string) <- lex string
        (value, string) <- readsPrec 11 string
        [(Just value, string)]

maybe :: b -> (a -> b) -> Maybe a -> b
maybe n f Nothing = n
maybe n f (Just x) = f x

instance Functor Maybe where
  fmap f Nothing = Nothing
  fmap f (Just x) = Just (f x)

instance Applicative Maybe where
  pure = Just
  (<*>) = ap

instance Monad Maybe where
  (Just x) >>= k = k x
  Nothing >>= k = Nothing

instance MonadFail Maybe where
  fail s = Nothing

instance Foldable Maybe where
  foldr f z = foldr f z . toList
  toList = \case
    Nothing -> []
    Just x -> [x]

instance Traversable Maybe where
  traverse f = \case
    Nothing -> pure Nothing
    Just a -> Just <$> f a

-- What is there of either, put together if both.
instance (Semigroup a) => Semigroup (Maybe a) where
  Nothing <> b = b
  a <> Nothing = a
  Just a <> Just b = Just (a <> b)

instance (Semigroup a) => Monoid (Maybe a) where
  mempty = Nothing

isJust :: Maybe a -> Bool
isJust = \case
  Just _ -> True
  Nothing -> False

isNothing :: Maybe a -> Bool
isNothing = \case
  Just _ -> False
  Nothing -> True

fromJust :: Maybe a -> a
fromJust = \case
  Just a -> a
  Nothing -> error "Maybe.fromJust: Nothing"

fromMaybe :: a -> Maybe a -> a
fromMaybe fallback = \case
  Just a -> a
  Nothing -> fallback

listToMaybe :: [a] -> Maybe a
listToMaybe = \case
  a : _ -> Just a
  [] -> Nothing

maybeToList :: Maybe a -> [a]
maybeToList = \case
  Just a -> [a]
  Nothing -> []

catMaybes :: [Maybe a] -> [a]
catMaybes xs = [a | Just a <- xs]

mapMaybe :: (a -> Maybe b) -> [a] -> [b]
mapMaybe f xs = [b | Just b <- map f xs]
