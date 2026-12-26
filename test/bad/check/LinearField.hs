{-# LANGUAGE LinearTypes #-}
module LinearField where

{-# LANGUAGE GADTs #-}

-- Where LinearTypes is on, a field declared with a plain arrow is not
-- linear: the constructor may use it more than once.
data Ur a where
  Ur :: a -> Ur a

made :: a %1 -> Ur a
made x = Ur x
