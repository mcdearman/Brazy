{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What is known of a term in scope while Core is translated into the
-- sequent IR: what it is called, whether it is held evaluated, and whether
-- it is still to be evaluated where it is given evidence.
module Generate.Binding.Term where

import Core.Representation (Representation)
import Data.Kind (Type)
import Data.Text (Text)
import Generate.Global (Global)
import Generate.Variable (Variable)
import Semantic.Scope (Environment)
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Prelude hiding (words)

type Binding :: Environment -> Type
data Binding scope
  = Binding
      { name :: !Variable,
        strict :: !Bool,
        -- | Whether the variable is yet to be evaluated even where it is
        -- given evidence. A definition that takes evidence is a function of
        -- it and nothing to evaluate, but a name for what a newtype wraps is
        -- whatever was wrapped, and that is evaluated to the function first.
        delayed :: !Bool
      }
  | -- | A value that is not boxed, as the names of the words it is.
    Bare
      { representation :: !Representation,
        words :: ![Text]
      }
  | -- | A definition at the top of a module that is not boxed: a function of
    -- nothing that gives it.
    Constant
      { representation :: !Representation,
        global :: !Global
      }

binding :: Variable -> Binding scope
binding name = Binding {name, strict = False, delayed = False}

instance Shift0.Functor Binding where
  map = Shift.mapDefault

instance Shift.Functor Binding where
  map _ = renew

-- |
-- The same variable, seen from another scope.
renew :: Binding scope -> Binding scope'
renew = \case
  Binding {name, strict, delayed} -> Binding {name, strict, delayed}
  Bare {representation, words} -> Bare {representation, words}
  Constant {representation, global} -> Constant {representation, global}
