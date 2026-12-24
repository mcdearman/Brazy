module RankNArguments where

import Data.Kind (Strict)

-- A synonym for a function whose argument has a scheme.
type Natural = (forall a. [a] -> [a]) -> Int

lengths :: Natural
lengths f = length (f [True]) + length (f "ab")

-- A field that is such a function.
data Runner = Runner {run :: (forall a. a -> a) -> Int}

runner :: Runner
runner = Runner (\f -> f 1)

ran :: Int
ran = run runner id

-- Arguments of each kind, one after another.
mixed :: Int -> (forall a. a -> a) -> !Int -> ~!Strict Int -> (forall a. (Show a) => a -> String) -> String
mixed a f b c g = g (f a + b + c)

-- A scheme of a strict function: a lazy one such as id is not that.
held :: (forall a. !a -> a) -> Int
held f = f 1

mixedUse :: String
mixedUse = mixed 1 id 2 3 show

lengthsUse :: Int
lengthsUse = lengths reverse

heldUse :: Int
heldUse = held (\x -> x)
