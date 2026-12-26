module SubsumeConstraint where

shows :: (forall a. Show a => a -> String) -> String
shows f = f True

showing :: ((forall a. (Show a, Eq a) => a -> String) -> String) -> String
showing h = h (\v -> show (v == v))

-- What shows is given has to work with Show alone, and what showing gives
-- needs Eq as well.
x :: String
x = showing shows
