-- |
-- Finding out how the values of a type are kept, where that has to be
-- known: wherever a value is bound, given to a function that takes it
-- evaluated, or held by a constructor. It need not be known where a value is
-- only what a function gives and is passed on.
module Semantic.Check.Representation (known, raw) where

import Control.Monad.ST (ST)
import Core.Representation (Representation (Boxed))
import qualified Core.Representation as Representation (known)
import Error (varyingRepresentation)
import Semantic.Check.Context (Context)
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

-- |
-- How the values of a type are kept, once everything is worked out. If the
-- type's kind has a variable for it, there is no saying, and it is an error
-- to ask. The type is looked at now, where its variables are in scope.
known :: Context s scope -> Position -> Unify.Type s scope -> ST s (Unify.Solve s Representation)
known context position typex = do
  representation <- Unify.representation context position typex
  pure $ do
    representation <- Unify.solve context position representation
    case Representation.known representation of
      Just representation -> pure representation
      Nothing -> varyingRepresentation position

-- |
-- Whether the values of a type are kept in any other way than boxed, so
-- that they are always evaluated.
raw :: Context s scope -> Position -> Unify.Type s scope -> ST s (Unify.Solve s Bool)
raw context position typex = fmap (/= Boxed) <$> known context position typex
