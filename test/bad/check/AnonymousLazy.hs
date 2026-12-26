module AnonymousLazy where

type Counter = newtype (exists s. (s, s -> Int))

counter :: Counter
counter = newtype (0 :: Int, id)

-- A binding is matched late, so it cannot open what hides a type.
value :: Int
value = let (newtype (start, out)) = counter in out start
