{-# LANGUAGE LinearTypes #-}
module LinearDo where

-- What a do block does after an action, the monad may do more than once.
after :: Int %1 -> IO Int
after x = do
  print 0
  pure x
