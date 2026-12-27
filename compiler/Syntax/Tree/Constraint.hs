{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Parser syntax tree for constraints
module Syntax.Tree.Constraint where

import Control.Applicative ((<**>))
import qualified Control.Applicative as Applicative (some)
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Vector.Strict as Strict.Vector
import Syntax.FreeVariables (FreeTypeVariables (..))
import Syntax.Parser
  ( Parser,
    asum,
    betweenParens,
    position,
    token,
    try,
  )
import Syntax.Position (Position)
import Syntax.Printer (Printed)
import qualified Syntax.Printer as Printer
import qualified Syntax.Tree.Marked as Marked
import {-# SOURCE #-} Syntax.Tree.Scheme (Scheme)
import {-# SOURCE #-} qualified Syntax.Tree.Scheme as Scheme (free, printParameter)
import Syntax.Tree.Type (Type)
import qualified Syntax.Tree.Type as Type
import Prelude hiding (print)

data Constraint position
  = -- |
    --  > x :: F a => a
    --  >      ^^^
    Constraint
      { startPosition :: !position,
        classVariable :: !(Marked.QualifiedConstructorIdentifier position),
        typeVariable :: !(Marked.VariableIdentifier position),
        arguments :: !(Strict.Vector (Type position))
      }
  | Equality
      { startPosition :: !position,
        left :: !(Type position),
        right :: !(Type position)
      }
  | -- |
    -- > f :: forall a. (Num a, x :: a). a
    -- >                        ^^^^^^
    --
    -- A parameter the scheme names, under @SchemeParameters@, with its own
    -- scheme. It is parsed only in a scheme (see "Syntax.Tree.Scheme").
    Parameter
      { startPosition :: !position,
        name :: !(Marked.VariableIdentifier position),
        scheme :: !(Scheme position)
      }
  deriving (Show)

instance FreeTypeVariables Constraint where
  freeTypeVariables = \case
    Constraint {typeVariable, arguments} -> typeVariable : foldMap freeTypeVariables arguments
    Equality {left, right} -> freeTypeVariables left ++ freeTypeVariables right
    Parameter {scheme} -> Scheme.free scheme

parse :: Parser (Constraint Position)
parse =
  asum
    [ let equality startPosition left right =
            Equality
              { startPosition,
                left,
                right
              }
       in equality <$> position <*> try (Type.parse <* token "~") <*> Type.parse,
      let body =
            asum
              [ makeSimple <$> position <*> Marked.parse,
                betweenParens $
                  makeComplex
                    <$> position
                    <*> Marked.parse
                    <*> (Strict.Vector.fromList <$> Applicative.some Type.parse3)
              ]
          makeSimple startPosition typeVariable classVariable =
            Constraint
              { startPosition,
                classVariable,
                typeVariable,
                arguments = Strict.Vector.empty
              }
          makeComplex startPosition typeVariable arguments classVariable =
            Constraint
              { startPosition,
                classVariable,
                typeVariable,
                arguments
              }
       in Marked.parse <**> body
    ]

print :: Constraint unit -> Printed
print = \case
  Constraint {classVariable, typeVariable, arguments}
    | null arguments -> Marked.print classVariable <> Marked.print typeVariable
    | otherwise ->
        mconcat
          [ Marked.print classVariable,
            Printer.token "(",
            Marked.print typeVariable,
            foldMap Type.print3 arguments,
            Printer.token ")"
          ]
  Equality {left, right} -> mconcat [Type.print left, Printer.token "~", Type.print right]
  Parameter {name, scheme} -> mconcat [Marked.print name, Printer.token "::", Scheme.printParameter scheme]
