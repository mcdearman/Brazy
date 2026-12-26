module Syntax.Tree.Scheme where

import Syntax.Parser (Parser)
import Syntax.Position (Position)
import Syntax.Printer (Printed)
import Syntax.Tree.Marked (Marked)
import Syntax.Variable (VariableIdentifier)

data Scheme position

instance (Show position) => Show (Scheme position)

parseQuantified :: Parser (Scheme Position)

parseLevity :: Parser (Scheme Position)

parseForall :: Parser (Scheme Position)

parseConstrained :: Parser (Scheme Position)

parseExists :: Parser (Scheme Position)

printExists :: Scheme unit -> Printed

free :: Scheme position -> [Marked VariableIdentifier position]

printParameter :: Scheme unit -> Printed
