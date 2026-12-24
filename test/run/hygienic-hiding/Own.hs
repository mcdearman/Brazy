module Own (fromOption) where

-- Hiding a type with a list after it hides the type and the constructors in
-- the list, as an import list would bring them in. So Prelude's Just is
-- hidden and the Just of Options is the only one in scope, and Prelude's
-- Nothing, which is not in the list, is still in scope.
import Prelude hiding (Maybe (Just))
import qualified Prelude
import Options (Option (..))

fromOption :: Option -> Prelude.Maybe Char
fromOption (Just c) = Prelude.Just c
fromOption None = Nothing
