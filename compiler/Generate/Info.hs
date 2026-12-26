-- |
-- Whether a levity of Core is strict, for "Sequent.FromCore". Only @Lazy@,
-- @Strict@ and @Kept@ are expected; any other type is an error.
module Generate.Info where

import Core.Tree.Type (Type)
import qualified Core.Tree.Type as Type
import qualified Semantic.Index.Type2 as Type2

strict :: Type scope -> Bool
strict = \case
  Type.Constructor Type2.Lazy -> False
  Type.Constructor Type2.Strict -> True
  Type.Call (Type.Constructor Type2.Kept) _ -> True
  _ -> error "bad type info"
