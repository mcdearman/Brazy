-- |
-- The unboxed types: @Int#@ and @Double#@. A value of one is always
-- evaluated. It is the value of an @Int@ or a @Double@, held as that is, so
-- it is never a thunk, and a name for one is always bound strictly.
module Semantic.Check.Unboxed (unboxed) where

import Core.Tree.Type (TypeF (..))
import qualified Semantic.Index.Type2 as Type2

-- |
-- Whether a type is known to be an unboxed type.
unboxed :: TypeF logical scope -> Bool
unboxed = \case
  Constructor Type2.UnboxedInt -> True
  Constructor Type2.UnboxedDouble -> True
  _ -> False
