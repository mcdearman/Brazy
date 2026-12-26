module AnonymousMonomorphic where

-- What an anonymous newtype holds has to be as polymorphic as it says.
wrong :: newtype (forall a. a -> a)
wrong = newtype not
