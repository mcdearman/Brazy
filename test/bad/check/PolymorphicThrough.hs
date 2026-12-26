module PolymorphicThrough where

data Any = Any (forall a. a -> ())

twice :: (a -> a) -> a -> a
twice f x = f (f x)

-- twice takes its a to be one type, and Any is a function of a
-- polymorphic argument, not of an Any.
wrong :: Any
wrong = Any `twice` (\_ -> ())
