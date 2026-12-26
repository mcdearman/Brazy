module AnonymousNotNewtype where

-- An anonymous newtype is a type of its own, not what it holds.
wrong :: newtype Int
wrong = 3
