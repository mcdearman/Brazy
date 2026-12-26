{-# LANGUAGE LambdaCase #-}
-- A \case is strict only where it is checked against a strict arrow. Bound
-- by a let with no signature, its type is worked out from it alone, and it
-- is a lazy function, which is not one that is given its argument
-- evaluated.
module StrictLambdaCaseInferred where

useStrict :: (!Int -> Int) -> Int
useStrict f = f 21

x :: Int
x =
  let f = \case 0 -> 1; n -> n * 2
   in useStrict f
