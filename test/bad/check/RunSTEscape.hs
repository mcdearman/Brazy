module RunSTEscape where

import Control.Monad.ST (ST, runST)
import Data.Kind (Region, Type)

-- Nothing that a Tag holds says that its parameter is a region, so its
-- kind is written.
type Tag :: Region -> Type
data Tag s = Tag

make :: ST s (Tag s)
make = pure Tag

wrong :: ()
wrong = case runST make of Tag -> ()
