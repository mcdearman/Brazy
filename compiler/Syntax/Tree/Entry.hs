{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Parser syntax tree for constructor entries
module Syntax.Tree.Entry where

import Syntax.Parser
  ( Parser,
    bang,
    asum,
    betweenParens,
    position,
    token,
    try,
  )
import Syntax.Position (Position)
import qualified Syntax.Tree.Constraints as Constraints (Constraints (..))
import Syntax.Tree.Scheme (Scheme)
import qualified Syntax.Tree.Scheme as Scheme
import Syntax.Tree.Type (Type)
import qualified Syntax.Tree.Type as Type

data Entry
  = -- |
    -- > data T = A B
    -- >            ^
    Lazy
      { startPosition :: !Position,
        entry :: !(Scheme Position)
      }
  | -- |
    -- > data T = A !B
    -- >            ^^
    Strict
      { startPosition :: !Position,
        entry :: !(Scheme Position)
      }
  | Polymorphic
      { startPosition :: !Position,
        levity :: !(Type Position),
        entry :: !(Scheme Position)
      }
  | -- |
    -- > newtype T = A (~B)
    -- >                ^^
    --
    -- Held in a thunk: for a newtype, whose field is otherwise held as it
    -- is, this makes it a type of its own around what it holds. For data it
    -- is what a field with nothing written is.
    Thunked
      { startPosition :: !Position,
        entry :: !(Scheme Position)
      }
  deriving (Show)

-- |
-- The entry made strict if nothing is written to say how it is held.
strictly :: Entry -> Entry
strictly = \case
  Lazy {startPosition, entry} -> Strict {startPosition, entry}
  entry -> entry

-- |
-- Whether an entry says how it is held, other than as a value held as it
-- is: in a thunk, or with a levity of its own, written outside its brackets
-- or inside them.
boxing :: Entry -> Bool
boxing = \case
  Thunked {} -> True
  Polymorphic {} -> True
  Lazy {entry}
    | Constraints.Value {} <- Scheme.constraints entry -> True
  _ -> False

parse :: Parser (Scheme Position) -> Parser Entry
parse written =
  asum
    [ strict
        <$> (position <* bang)
        <*> asum
          [ -- A tuple is in brackets as well, and is a type.
            try $ betweenParens (Scheme.held <$> Scheme.parse),
            Scheme.held . Scheme.mono <$> Type.parse3
          ],
      polymorphic
        <$> (position <* token "~!")
        <*> Type.parse3
        <*> asum
          [ -- A tuple is in brackets as well, and is a type.
            try $ betweenParens (Scheme.held <$> Scheme.parse),
            Scheme.held . Scheme.mono <$> Type.parse3
          ],
      thunked,
      try $ betweenParens thunked,
      try $ lazy <$> scheme,
      lazy <$> betweenParens (Scheme.held <$> Scheme.parse)
    ]
  where
    scheme = Scheme.held <$> written
    thunked =
      thunk
        <$> (position <* token "~")
        <*> asum
          [ -- A tuple is in brackets as well, and is a type.
            try $ betweenParens (Scheme.held <$> Scheme.parse),
            Scheme.held . Scheme.mono <$> Type.parse3
          ]
    thunk startPosition entry =
      Thunked
        { startPosition,
          entry
        }
    lazy entry =
      Lazy
        { startPosition = Scheme.startPosition entry,
          entry
        }
    strict startPosition entry =
      Strict
        { startPosition,
          entry
        }
    polymorphic startPosition levity entry =
      Polymorphic
        { startPosition,
          levity,
          entry
        }
