module Control.Monad
  ( Functor (..),
    Monad (..),
    MonadFail (..),
    MonadPlus (..),
    mapM,
    mapM_,
    forM,
    forM_,
    sequence,
    sequence_,
    (=<<),
    (>=>),
    (<=<),
    forever,
    void,
    join,
    msum,
    mfilter,
    filterM,
    mapAndUnzipM,
    zipWithM,
    zipWithM_,
    foldM,
    foldM_,
    replicateM,
    replicateM_,
    guard,
    when,
    unless,
    liftM,
    liftM2,
    liftM3,
    liftM4,
    liftM5,
    ap,
    (<$!>),
  )
where

import Control.Applicative (Alternative (empty, (<|>)))
import Data.Foldable (forM_, msum)
import Data.Functor (void)
import Data.Traversable (forM)

class (Alternative m, Monad m) => MonadPlus m where
  mzero :: m a
  mzero = empty

  mplus :: m a -> m a -> m a
  mplus = (<|>)

instance MonadPlus Maybe

instance MonadPlus []

instance MonadPlus IO

infixr 1 =<<

(=<<) :: (Monad m) => (a -> m b) -> m a -> m b
f =<< x = x >>= f

infixr 1 >=>

(>=>) :: (Monad m) => (a -> m b) -> (b -> m c) -> a -> m c
(f >=> g) a = f a >>= g

infixr 1 <=<

(<=<) :: (Monad m) => (b -> m c) -> (a -> m b) -> a -> m c
(g <=< f) a = f a >>= g

forever :: (Applicative f) => f a -> f b
forever a = a *> forever a

mfilter :: (MonadPlus m) => (a -> Bool) -> m a -> m a
mfilter p ma = do
  a <- ma
  if p a then pure a else mzero

filterM :: (Applicative m) => (a -> m Bool) -> [a] -> m [a]
filterM p = foldr (\x rest -> (\keep -> if keep then (x :) else id) <$> p x <*> rest) (pure [])

mapAndUnzipM :: (Applicative m) => (a -> m (b, c)) -> [a] -> m ([b], [c])
mapAndUnzipM f xs = unzip <$> traverse f xs

zipWithM :: (Applicative m) => (a -> b -> m c) -> [a] -> [b] -> m [c]
zipWithM f xs ys = sequenceA (zipWith f xs ys)

zipWithM_ :: (Applicative m) => (a -> b -> m c) -> [a] -> [b] -> m ()
zipWithM_ f xs ys = foldr (\a rest -> a *> rest) (pure ()) (zipWith f xs ys)

foldM :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m b
foldM f z0 xs = foldr (\x k z -> f z x >>= k) pure xs z0

foldM_ :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m ()
foldM_ f z xs = foldM f z xs >> pure ()

replicateM :: (Applicative m) => Int -> m a -> m [a]
replicateM n a = if n <= 0 then pure [] else (:) <$> a <*> replicateM (n - 1) a

replicateM_ :: (Applicative m) => Int -> m a -> m ()
replicateM_ n a = if n <= 0 then pure () else a *> replicateM_ (n - 1) a

guard :: (Alternative f) => Bool -> f ()
guard condition = if condition then pure () else empty

when :: (Applicative f) => Bool -> f () -> f ()
when condition action = if condition then action else pure ()

unless :: (Applicative f) => Bool -> f () -> f ()
unless condition action = if condition then pure () else action

liftM2 :: (Monad m) => (a1 -> a2 -> r) -> m a1 -> m a2 -> m r
liftM2 f a b = do
  x <- a
  y <- b
  pure (f x y)

liftM3 :: (Monad m) => (a1 -> a2 -> a3 -> r) -> m a1 -> m a2 -> m a3 -> m r
liftM3 f a b c = do
  x <- a
  y <- b
  z <- c
  pure (f x y z)

liftM4 :: (Monad m) => (a1 -> a2 -> a3 -> a4 -> r) -> m a1 -> m a2 -> m a3 -> m a4 -> m r
liftM4 f a b c d = do
  x <- a
  y <- b
  z <- c
  w <- d
  pure (f x y z w)

liftM5 :: (Monad m) => (a1 -> a2 -> a3 -> a4 -> a5 -> r) -> m a1 -> m a2 -> m a3 -> m a4 -> m a5 -> m r
liftM5 f a b c d e = do
  x <- a
  y <- b
  z <- c
  w <- d
  v <- e
  pure (f x y z w v)

infixl 4 <$!>

(<$!>) :: (Monad m) => (a -> b) -> m a -> m b
f <$!> m = do
  x <- m
  let z = f x
  z `seq` pure z

liftM :: (Monad m) => (a -> b) -> m a -> m b
liftM f a = do
  a' <- a
  return (f a')

ap :: (Monad m) => m (a -> b) -> m a -> m b
ap f a = do
  f' <- f
  a' <- a
  return (f' a')

join :: (Monad m) => m (m a) -> m a
join m = do
  m <- m
  m
