-- |
-- The builtin type @Pointer@ of regions, written as Haskell source: a place
-- in a region that holds a value. It has no constructors: a pointer is the
-- runtime's, made and used by the primitives of "Hazy" that
-- "Control.Monad.ST.Region" gives types to, and the checker knows its first
-- argument as a region.
module Builtin.Pointer where

import Builtin (builtinData)
import Core.Tree.Data (Data)
import Data.Text (pack)
import qualified Semantic.Index.Type2 as Type2
import Semantic.Resolve.Bindings (Bindings)

bindings :: Bindings () scope
definition :: Data scope
(bindings, definition) =
  Type2.Pointer
    `builtinData` pack
      """
      module X where

      import {-# BUILTIN #-} Hazy

      type Pointer :: Region -> Type -> Type
      data Pointer r a
      """
