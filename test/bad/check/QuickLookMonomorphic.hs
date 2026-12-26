module QuickLookMonomorphic where

ids :: [forall a. a -> a]
ids = [id]

-- Quick Look makes the list's element type polymorphic, but a function
-- of one type is not polymorphic.
wrong :: [forall a. a -> a]
wrong = not : ids
