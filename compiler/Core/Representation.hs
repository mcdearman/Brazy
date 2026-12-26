-- |
-- How the values of a type are kept, as the type's kind says: @TYPE r@ is
-- the kind of the types whose values are kept as @r@, and @Type@ is
-- @TYPE Boxed@. This is a representation that is known, with no variable in
-- it. The type checker asks for one wherever a value is bound, given to a
-- function or held, and what is done with the value goes by it.
module Core.Representation
  ( Representation (..),
    known,
    write,
  )
where

import Core.Tree.Type (TypeF (..))
import qualified Semantic.Index.Type2 as Type2

data Representation
  = -- | A pointer to something that is counted, or a tagged word.
    Boxed
  | -- | A machine word, with no tag.
    RawInt
  | -- | The 64 bits of a double.
    RawDouble
  | -- | The fields of a struct, side by side.
    Fields [Representation]
  deriving (Show, Eq)

-- |
-- The representation a type of the kind @Representation@ is, if there is no
-- variable in it.
known :: TypeF logical scope -> Maybe Representation
known = \case
  Constructor Type2.Boxed -> Just Boxed
  Constructor Type2.RawInt -> Just RawInt
  Constructor Type2.RawDouble -> Just RawDouble
  Constructor Type2.NoFields -> Just (Fields [])
  Call (Call (Constructor Type2.Fields) field) rest -> do
    field <- known field
    rest <- known rest
    case rest of
      Fields fields -> Just (Fields (field : fields))
      _ -> Nothing
  _ -> Nothing

-- |
-- A representation as the type that says it.
write :: Representation -> TypeF logical scope
write = \case
  Boxed -> Constructor Type2.Boxed
  RawInt -> Constructor Type2.RawInt
  RawDouble -> Constructor Type2.RawDouble
  Fields fields -> foldr beside (Constructor Type2.NoFields) fields
  where
    beside field rest = Constructor Type2.Fields `Call` write field `Call` rest
