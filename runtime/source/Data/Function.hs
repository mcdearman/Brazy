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

id :: a -> a
id x = x

const :: a -> b -> a
const x _ = x

infixr 9 .

(.) :: (b -> c) -> (a -> b) -> a -> c
f . g = \x -> f (g x)

flip :: (a -> b -> c) -> b -> a -> c
flip f x y = f y x

infixr 0 $

($) :: (a -> b) -> a -> b
($) = id

infixl 1 &

(&) :: a -> (a -> b) -> b
a & f = f a

fix :: (a -> a) -> a
fix f = let a = f a in a

infixl 0 `on`

on :: (b -> b -> c) -> (a -> b) -> a -> a -> c
on combine f a b = combine (f a) (f b)
