module Syntax.Tree.Type where

import Syntax.FreeVariables (FreeTypeVariables)
import Syntax.Parser (Parser)
import Syntax.Position (Position)
import Syntax.Printer (Printed)
import Prelude hiding (print)

data Type position

instance (Show position) => Show (Type position)

instance FreeTypeVariables Type

parse :: Parser (Type Position)

parse3 :: Parser (Type Position)

print :: Type unit -> Printed

print3 :: Type unit -> Printed
