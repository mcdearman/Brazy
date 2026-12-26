{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A constructor in a data type's declaration, checked into what solving it
-- gives: what it holds. A constructor of a type declared with @where@,
-- which says the type it makes, is checked in
-- "Semantic.Check.Go.TypeDefinition".
module Semantic.Check.Go.Constructor where

import Control.Monad.ST (ST)
import Data.Foldable (toList)
import Semantic.Check.Context (Context (..))
import qualified Semantic.Check.Go.Entry as Entry
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Constructor (Constructor (..), Shape (Ordinary))
import qualified Semantic.Unify as Unify

-- |
-- A constructor, with how each of the things it holds is kept.
check :: Context s scope -> Constructor Resolve scope -> ST s ([Unify.Type s scope], Unify.Solve s (Constructor Check scope))
check context constructor = case constructor of
  -- A constructor comes from the resolver this way only when it was
  -- declared with its type's parameters in scope.
  Constructor {position, name, syntax, entries} -> do
    entries <- traverse (Entry.check context) entries
    pure $ (,) (fst <$> toList entries) $ do
      entries <- traverse snd entries
      pure Constructor {position, name, syntax, entries, shape = Ordinary}
