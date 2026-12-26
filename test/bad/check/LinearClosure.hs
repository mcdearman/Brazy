{-# LANGUAGE LinearTypes #-}
module LinearClosure where

-- A local function that uses what is linear may be called once.
both :: a %1 -> (a, a)
both x = (later (), later ())
  where
    later () = x
