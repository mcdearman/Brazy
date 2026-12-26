{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What the checker says of a program that is not wrong, but that is likely
-- not what was meant, as GHC warns of it. A check cannot stop to say it: it
-- is a cell that is worked out when something first needs it, so a warning
-- is kept, with every other one of the program, and said by whoever started
-- the compiler once checking is done (see "Semantic.Check.Go.Module").
module Semantic.Check.Warning
  ( Warning (..),
    Type (..),
    describe,
    arrange,
    unreachable,
    inaccessible,
  )
where

import Data.List (groupBy, sortOn)
import Data.Text (unpack)
import Syntax.Position (Position, column, file, line)

data Warning = Warning
  { typex :: !Type,
    position :: !Position,
    message :: !String
  }

data Type
  = -- | A branch whose constructor makes no value of the type matched.
    UnreachableBranch
  | -- | A signature whose context says two types are the same that
    -- cannot be.
    InaccessibleSignature
  deriving (Show, Eq)

-- |
-- A warning as it is said: where, what kind, and what.
describe :: Warning -> String
describe Warning {typex, position, message} =
  concat
    [ unpack (file position),
      ":",
      show (line position),
      ":",
      show (column position),
      " [",
      show typex,
      "] ",
      message
    ]

-- |
-- Warnings in the order of where they are, each once: a declaration that is
-- checked again warns again.
arrange :: [Warning] -> [Warning]
arrange = map head . group . sortOn place
  where
    place Warning {typex, position} = (file position, line position, column position, show typex)
    group = groupBy (\left right -> place left == place right)

-- |
-- A match on a constructor that cannot have made what is matched, since
-- the type it makes and the type of what is matched cannot be the same.
unreachable :: Position -> Warning
unreachable position =
  Warning
    { typex = UnreachableBranch,
      position,
      message = "this branch can never be reached: no value of the type matched is made with this constructor"
    }

-- |
-- A signature that can never be used, since what its context says is the
-- same cannot be.
inaccessible :: Position -> Warning
inaccessible position =
  Warning
    { typex = InaccessibleSignature,
      position,
      message = "this signature can never be used: its context says two types are the same that cannot be"
    }
