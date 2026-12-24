module Data.Traversable
  ( Traversable (..),
    for,
    forM,
    forAccumM,
    mapAccumL,
    mapAccumR,
    mapAccumM,
    fmapDefault,
    foldMapDefault,
  )
where

import Control.Applicative (Const (..))
import Data.Functor.Identity (Identity (..))
import {-# BUILTIN #-} Hazy.Builtin

for :: (Traversable t, Applicative f) => t a -> (a -> f b) -> f (t b)
for xs f = traverse f xs

forM :: (Traversable t, Monad m) => t a -> (a -> m b) -> m (t b)
forM xs f = mapM f xs

-- What is carried along from the left, or from the right.
newtype StateL s a = StateL (s -> (s, a))

newtype StateR s a = StateR (s -> (s, a))

instance Functor (StateL s) where
  fmap f (StateL k) = StateL $ \s -> let (s', v) = k s in (s', f v)

instance Applicative (StateL s) where
  pure x = StateL (\s -> (s, x))
  StateL kf <*> StateL kv = StateL $ \s ->
    let (s', f) = kf s
        (s'', v) = kv s'
     in (s'', f v)

instance Functor (StateR s) where
  fmap f (StateR k) = StateR $ \s -> let (s', v) = k s in (s', f v)

instance Applicative (StateR s) where
  pure x = StateR (\s -> (s, x))
  StateR kf <*> StateR kv = StateR $ \s ->
    let (s', v) = kv s
        (s'', f) = kf s'
     in (s'', f v)

-- What is carried along from the left, through a monad.
newtype StateM s m a = StateM (s -> m (s, a))

instance (Monad m) => Functor (StateM s m) where
  fmap f (StateM k) = StateM $ \s -> k s >>= \(s', v) -> return (s', f v)

instance (Monad m) => Applicative (StateM s m) where
  pure x = StateM (\s -> return (s, x))
  StateM kf <*> StateM kv = StateM $ \s ->
    kf s >>= \(s', f) -> kv s' >>= \(s'', v) -> return (s'', f v)

forAccumM :: (Monad m, Traversable t) => s -> t a -> (s -> a -> m (s, b)) -> m (s, t b)
forAccumM s t f = mapAccumM f s t

mapAccumL :: (Traversable t) => (s -> a -> (s, b)) -> s -> t a -> (s, t b)
mapAccumL f s t = run (traverse (\a -> StateL (\s' -> f s' a)) t) s
  where
    run (StateL k) = k

mapAccumR :: (Traversable t) => (s -> a -> (s, b)) -> s -> t a -> (s, t b)
mapAccumR f s t = run (traverse (\a -> StateR (\s' -> f s' a)) t) s
  where
    run (StateR k) = k

mapAccumM :: (Monad m, Traversable t) => (s -> a -> m (s, b)) -> s -> t a -> m (s, t b)
mapAccumM f s t = run (traverse (\a -> StateM (\s' -> f s' a)) t) s
  where
    run (StateM k) = k

fmapDefault :: (Traversable t) => (a -> b) -> t a -> t b
fmapDefault f = runIdentity . traverse (Identity . f)

foldMapDefault :: (Traversable t, Monoid m) => (a -> m) -> t a -> m
foldMapDefault f = getConst . traverse (Const . f)
