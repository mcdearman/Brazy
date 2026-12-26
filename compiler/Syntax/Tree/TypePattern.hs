{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A type variable where it is bound rather than used, as after @forall@ or
-- in an instance head, with where it was written and, after a @forall@, the
-- kind written for it, if there is one.
module Syntax.Tree.TypePattern where

import qualified Data.Strict.Maybe as Strict (Maybe (..))
import Syntax.Parser (Parser, betweenParens, token, (<|>))
import qualified Syntax.Parser as Parser
import Syntax.Position (Position)
import Syntax.Printer (Printed)
import qualified Syntax.Printer as Printer
import Syntax.Tree.Type (Type)
import qualified Syntax.Tree.Type as Type
import Syntax.Variable (VariableIdentifier)
import qualified Syntax.Variable as Variable
import Prelude hiding (print)

data TypePattern position = TypePattern
  { position :: !position,
    name :: !VariableIdentifier,
    kind :: !(Strict.Maybe (Type position))
  }
  deriving (Show)

parse :: Parser (TypePattern Position)
parse = typePattern <$> Parser.position <*> Variable.parseTypeVariable
  where
    typePattern position name = TypePattern {position, name, kind = Strict.Nothing}

-- |
-- A variable that may be given a kind, as in
-- @forall (r :: Representation) (a :: TYPE r). a@.
parseKinded :: Parser (TypePattern Position)
parseKinded = parse <|> betweenParens (kinded <$> parse <* token "::" <*> Type.parse)
  where
    kinded typePattern kind = typePattern {kind = Strict.Just kind}

print :: TypePattern position -> Printed
print TypePattern {name, kind} = case kind of
  Strict.Nothing -> Variable.print name
  Strict.Just kind ->
    mconcat [Printer.token "(", Variable.print name, Printer.token "::", Type.print kind, Printer.token ")"]
