module Data.Function
  ( id,
    const,
    (.),
    flip,
    ($),
    (&),
    fix,
    on,
  )
where

import Data.Kind (Representation, TYPE)

id :: a -> a
id x = x

const :: a -> b -> a
const x _ = x

infixr 9 .

-- What the last function gives may be kept in any way: it is only passed on.
(.) :: forall (r :: Representation) a b (c :: TYPE r). (b -> c) -> (a -> b) -> a -> c
f . g = \x -> f (g x)

flip :: (a -> b -> c) -> b -> a -> c
flip f x y = f y x

infixr 0 $

($) :: forall (r :: Representation) a (b :: TYPE r). (a -> b) -> a -> b
($) = id

infixl 1 &

(&) :: forall (r :: Representation) a (b :: TYPE r). a -> (a -> b) -> b
a & f = f a

fix :: (a -> a) -> a
fix f = let a = f a in a

infixl 0 `on`

on :: (b -> b -> c) -> (a -> b) -> a -> a -> c
on combine f a b = combine (f a) (f b)
