{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Parser syntax tree for constructors
module Syntax.Tree.Constructor where

import Data.Foldable (toList)
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Vector.Strict as Strict.Vector
import Syntax.FreeVariables (TermBindingVariables (..))
import Syntax.Parser
  ( Parser,
    asum,
    betweenBraces,
    many,
    sepByComma,
    token,
    try,
    (<**>),
  )
import Syntax.Position (Position)
import Syntax.Tree.Entry (Entry)
import qualified Syntax.Tree.Entry as Entry
import Syntax.Tree.Field (Field)
import qualified Syntax.Tree.Field as Field
import qualified Syntax.Tree.Marked as Marked
import qualified Syntax.Tree.Scheme as Scheme
import qualified Syntax.Tree.Type as Type

data Constructor position
  = -- |
    --  > data T = A B
    --  >          ^^^
    Constructor
      { constructor :: !(Marked.Constructor position),
        entries :: !(Strict.Vector Entry)
      }
  | -- |
    --  > data T = A :+ B
    --  >          ^^^^^^
    Infix
      { left :: !Entry,
        constructor :: !(Marked.Constructor position),
        right :: !Entry
      }
  | -- |
    --  > data T = A { x :: B }
    --  >          ^^^^^^^^^^^^
    Record
      { constructor :: !(Marked.Constructor position),
        fields :: !(Strict.Vector (Field position))
      }
  deriving (Show)

-- |
-- The constructor with each field that has nothing written made strict.
strictly :: Constructor position -> Constructor position
strictly = \case
  Constructor {constructor, entries} -> Constructor {constructor, entries = Entry.strictly <$> entries}
  Infix {left, constructor, right} -> Infix {left = Entry.strictly left, constructor, right = Entry.strictly right}
  Record {constructor, fields} -> Record {constructor, fields = strictField <$> fields}
  where
    strictField Field.Field {names, entry} = Field.Field {names, entry = Entry.strictly entry}

-- |
-- What a constructor holds, in order.
held :: Constructor position -> [Entry]
held = \case
  Constructor {entries} -> toList entries
  Infix {left, right} -> [left, right]
  Record {fields} -> [entry | Field.Field {names, entry} <- toList fields, _ <- toList names]

instance TermBindingVariables Constructor where
  termBindingVariables = \case
    Constructor {} -> []
    Infix {} -> []
    Record {fields} -> foldMap termBindingVariables fields

parseMany :: Parser (Strict.Vector (Constructor Position))
parseMany =
  asum
    [ Strict.Vector.fromList <$> ((:) <$> (token "=" *> parse) <*> many (token "|" *> parse)),
      pure Strict.Vector.empty
    ]

parse :: Parser (Constructor Position)
parse =
  asum
    [ try (infixx <$> Entry.parse (Scheme.mono <$> Type.parse2) <*> Marked.parseOperator)
        <*> Entry.parse (Scheme.mono <$> Type.parse2),
      Marked.parseLiteral
        <**> asum
          [ record <$> betweenBraces (Strict.Vector.fromList <$> sepByComma Field.parse),
            constructor . Strict.Vector.fromList <$> many (Entry.parse (Scheme.mono <$> Type.parse3))
          ]
    ]
  where
    infixx left constructor right = Infix {left, constructor, right}
    constructor entries constructor = Constructor {constructor, entries}
    record fields constructor = Record {constructor, fields}
