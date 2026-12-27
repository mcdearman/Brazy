-- |
-- The parameters a scheme names, as Freddy proposed:
--
-- > f :: forall a. (Num a, x :: a, y :: a). a
--
-- They belong to the scheme, as what it requires does, and not to an
-- arrow: what has the scheme is given them all at once, where it is used,
-- as the arguments it is written with first, and a definition of it takes
-- them all at once. It is not a function that is given one at a time, so
-- it is never given some of them. Its type is a 'Type2.Parameters' around
-- the function it would be if the parameters were written with arrows,
-- which is how what it is given is checked.
module Semantic.Check.Parameters (wanted) where

import Control.Monad.ST (ST)
import qualified Core.Tree.Type as Core
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Unify as Unify

-- |
-- How many parameters a scheme names, and the function they are inside, if
-- a type is known to be what such a scheme gives.
wanted :: Unify.Type s scope -> ST s (Maybe (Int, Unify.Type s scope))
wanted typex =
  Unify.settle typex >>= \case
    Core.Call function inner ->
      Unify.settle function >>= \case
        Core.Constructor (Type2.Parameters count) -> pure (Just (count, inner))
        _ -> pure Nothing
    _ -> pure Nothing
