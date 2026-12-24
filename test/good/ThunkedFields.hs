module ThunkedFields where

-- A field written to be held in a thunk. For data that is what a field with
-- nothing written is; for a newtype it makes a type around what it holds.
data Pair = Pair ~Int (~Bool) | Single {only :: ~Char}

data a :*: b = ~a :*: (~b)

newtype Later a = Later (~a)

newtype Kept a = Kept {kept :: ~[a]}

pair :: Pair
pair = Pair 1 True

later :: Later (Int, Pair)
later = Later (2, Single 'x')

both :: Int :*: Later Int
both = 1 :*: Later 2

lazily :: Kept Int -> Int
lazily ~(Kept xs) = length xs
