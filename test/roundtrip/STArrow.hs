{-# LANGUAGE Regions #-}

-- An ST arrow is shown as it is written.
module STArrow where

import Control.Monad.ST
import Control.Monad.ST.Region

twice :: (a -[s]> ()) -> a -[s]> ()
twice f a = f a >> f a

shown :: ()
shown = twice
