module Semantic.Check.Go.Constructor where

import Control.Monad.ST (ST)
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Go.Entry as Entry
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Constructor (Constructor (..))
import qualified Semantic.Unify as Unify

check :: Context s scope -> Constructor Resolve scope -> ST s (Unify.Solve s (Constructor Check scope))
check context constructor = case constructor of
  Constructor {position, name, syntax, entries} -> do
    entries <- traverse (Entry.check context) entries
    pure $ do
      entries <- sequence entries
      pure Constructor {position, name, syntax, entries}
