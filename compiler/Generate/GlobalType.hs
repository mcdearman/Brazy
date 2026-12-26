{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What is known of a top-level type when Core is translated into the
-- sequent IR: the global names of the instances that go with it.
module Generate.GlobalType where

import Data.Map (Map)
import qualified Data.Map as Map
import Generate.Global (Global)
import Generate.Layout (Layout)
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Scope as Scope

data GlobalType = GlobalType
  { classInstances :: !(Map (Type2.Index Scope.Global) Global),
    dataInstances :: !(Map (Type2.Index Scope.Global) Global),
    -- | How its values are laid out, where that has to be asked.
    layout :: !(Maybe Layout)
  }

indexClass :: GlobalType -> Type2.Index Scope.Global -> Global
GlobalType {classInstances} `indexClass` index = classInstances Map.! index

indexData :: GlobalType -> Type2.Index Scope.Global -> Global
GlobalType {dataInstances} `indexData` index = dataInstances Map.! index
