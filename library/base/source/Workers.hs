-- |
-- Work done side by side, for the compiler that Hazy makes of itself. There
-- are no threads here yet, so each piece of work is done when it is handed
-- out, and the next waits for it.
--
-- The compiler that GHC builds has another module of this name, which gives
-- each piece a green thread of its own. What comes of the work is the same.
module Workers (sideBySide) where

sideBySide :: ((Integer -> IO () -> IO ()) -> IO a) -> IO a
sideBySide hand = hand (\_ work -> work)
