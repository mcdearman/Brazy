module Data.Foldable
  ( Foldable (..),
    foldrM,
    foldlM,
    traverse_,
    for_,
    sequenceA_,
    asum,
    mapM_,
    forM_,
    sequence_,
    msum,
    concat,
    concatMap,
    and,
    or,
    any,
    all,
    maximumBy,
    minimumBy,
    notElem,
    find,
  )
where

import Control.Applicative (Alternative (empty, (<|>)))
import Control.Monad (MonadPlus)
import {-# BUILTIN #-} Hazy.Builtin
import Hazy.Helper (build, listFoldr)

foldrM :: (Foldable t, Monad m) => (a -> b -> m b) -> b -> t a -> m b
foldrM f z0 xs = foldl (\k x z -> f x z >>= k) pure xs z0

foldlM :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m b
foldlM f z0 xs = foldr (\x k z -> f z x >>= k) pure xs z0

traverse_ :: (Foldable t, Applicative f) => (a -> f b) -> t a -> f ()
traverse_ f = foldr (\x rest -> f x *> rest) (pure ())

for_ :: (Foldable t, Applicative f) => t a -> (a -> f b) -> f ()
for_ xs f = traverse_ f xs

sequenceA_ :: (Foldable t, Applicative f) => t (f a) -> f ()
sequenceA_ = foldr (\x rest -> x *> rest) (pure ())

asum :: (Foldable t, Alternative f) => t (f a) -> f a
asum = foldr (<|>) empty

mapM_ :: (Foldable t, Monad m) => (a -> m b) -> t a -> m ()
mapM_ f = sequence_ . map f . toList

forM_ :: (Foldable t, Monad m) => t a -> (a -> m b) -> m ()
forM_ xs f = traverse_ f xs

sequence_ :: (Foldable t, Monad m) => t (m a) -> m ()
sequence_ = foldr (>>) (return ())

msum :: (Foldable t, MonadPlus m) => t (m a) -> m a
msum = asum

concat :: (Foldable t) => t [a] -> [a]
concat xss = build (\c n -> foldr (\xs rest -> listFoldr c rest xs) n xss)

concatMap :: (Foldable t) => (a -> [b]) -> t a -> [b]
concatMap f xs = build (\c n -> foldr (\x rest -> listFoldr c rest (f x)) n xs)

and, or :: (Foldable t) => t Bool -> Bool
and = foldr (&&) True
or = foldr (||) False

any, all :: (Foldable t) => (a -> Bool) -> t a -> Bool
any p = or . map p . toList
all p = and . map p . toList

maximumBy :: (Foldable t) => (a -> a -> Ordering) -> t a -> a
maximumBy order = foldr1 (\a b -> if order a b == LT then b else a)

minimumBy :: (Foldable t) => (a -> a -> Ordering) -> t a -> a
minimumBy order = foldr1 (\a b -> if order a b == GT then b else a)

infix 4 `notElem`

notElem :: (Foldable t, Eq a) => a -> t a -> Bool
notElem x xs = not (elem x xs)

find :: (Foldable t) => (a -> Bool) -> t a -> Maybe a
find p = foldr (\x rest -> if p x then Just x else rest) Nothing
