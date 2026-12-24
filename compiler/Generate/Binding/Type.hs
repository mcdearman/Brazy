{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What is known of a type in scope while Core is translated into the
-- sequent IR: what the instances that go with it are called.
module Generate.Binding.Type where

import Data.Map (Map)
import Generate.Variable (Variable)
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0

data Binding scope = Binding
  { classInstances :: !(Map (Type2.Index scope) Variable),
    dataInstances :: !(Map (Type2.Index scope) Variable),
    -- | Of a struct at the top of a module: whether each field is a
    -- @Double#@, or else an @Int#@.
    struct :: !(Maybe [Bool])
  }

instance Shift0.Functor Binding where
  map = Shift.mapDefault

instance Shift.Functor Binding where
  map category Binding {classInstances, dataInstances, struct} =
    Binding
      { classInstances = Shift.mapInstances category classInstances,
        dataInstances = Shift.mapInstances category dataInstances,
        struct
      }
