{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- How a value of a data type is laid out, where that is not only its fields
-- as they are written: an unboxed struct, or a value that holds something
-- that is not boxed, which a struct that is boxed may be.
--
-- A value holds what is boxed first, and then the bits of what is not, so
-- that what it holds that is counted is all in one place. An unboxed struct
-- is its fields, in the order they are written. Either way an unboxed struct
-- that is a field is its own fields, in its place.
module Generate.Layout where

import Core.Representation (Representation (..))
import qualified Core.Representation as Representation (size)

data Layout = Layout
  { struct :: !Bool,
    -- | How each thing that each constructor holds is kept.
    held :: [[Representation]]
  }

-- |
-- What a value holds, given what each of its fields is: the words of each.
arrange :: [(Representation, [a])] -> [a]
arrange fields = [word | (Boxed, word) <- flat fields] ++ [word | (kept, word) <- flat fields, kept /= Boxed]

-- |
-- The words of some values, side by side, each with how it is kept.
flat :: [(Representation, [a])] -> [(Representation, a)]
flat fields = do
  (representation, words) <- fields
  case representation of
    Fields inner -> flat (split inner words)
    _ -> map ((,) representation) words

-- |
-- The words of a struct, as the words of each of its fields.
split :: [Representation] -> [a] -> [(Representation, [a])]
split [] _ = []
split (field : fields) words = (field, mine) : split fields rest
  where
    (mine, rest) = splitAt (Representation.size field) words
