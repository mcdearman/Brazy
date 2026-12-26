{-# LANGUAGE LambdaCase #-}
-- A \case can be a function that is given its argument evaluated, as a
-- lambda can: it is checked against the arrow it is wanted at.
module StrictLambdaCase where

useStrict :: (!Int -> Int) -> Int
useStrict f = f 21

useLazy :: (Int -> Int) -> Int
useLazy f = f 21

strictly :: Int
strictly = useStrict (\case 0 -> 1; n -> n * 2)

lazily :: Int
lazily = useLazy (\case 0 -> 1; n -> n * 2)

named :: Int
named =
  let f :: !Int -> !Int -> Int
      f = \case
        0 -> \_ -> 0
        n -> \case 0 -> n; m -> n + m
   in f 1 2

empty :: !() -> Int
empty = \case {}
