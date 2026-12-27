-- |
-- What the compiler calls the definitions of a program, the instances in
-- it, its modules, and the values it makes up.
module Generate.Mangle where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Text (Text, pack, unpack)
import qualified Data.Text.Lazy as Text.Lazy
import Data.Text.Lazy.Builder (Builder, fromString, fromText)
import qualified Data.Text.Lazy.Builder as Builder
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Type as Type
import qualified Semantic.Index.Type2 as Type2
import Semantic.Tree.Declaration (Key (..))
import Syntax.Lexer
  ( FullQualifiers (..),
    Qualifiers (..),
    runConstructorIdentifier,
    runVariableIdentifier,
    runVariableSymbol,
  )
import Syntax.Variable (ConstructorIdentifier, FullyQualifiedConstructorIdentifier (..), Variable (..))
import System.FilePath ((</>))

letters, letters' :: [Char]
letters = ['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['$', '_']
letters' = letters ++ ['0' .. '9']

-- |
-- Every name of a letter or more, shortest first.
names :: [Text]
names = map pack $ go [""]
  where
    go :: [String] -> [String]
    go post =
      let set = (:) <$> letters <*> post
          next = (:) <$> letters' <*> post
       in set ++ go next

data Brand
  = Class
  | Data

mangle :: Key -> Text
mangle = \case
  Named (VariableIdentifier name) -> runVariableIdentifier name
  Named (VariableSymbol name) -> runVariableSymbol name
  Unnamed index -> pack $ show index

mangleInstance ::
  (Type.Index scope -> FullyQualifiedConstructorIdentifier) ->
  Brand ->
  ConstructorIdentifier ->
  Type2.Index scope ->
  Text
mangleInstance run brand name target = Text.Lazy.toStrict $ Builder.toLazyText builder
  where
    builder =
      mconcat
        [ fromString "instance ",
          classx,
          fromString " ",
          datax
        ]
    classx = case brand of
      Class -> owner
      Data -> for target
    datax = case brand of
      Data -> owner
      Class -> for target
    owner = fromText $ runConstructorIdentifier name
    for target = case target of
      Type2.Index index -> qualify (run index)
      Type2.Lifted Constructor.Index {typeIndex, constructorIndex} ->
        -- todo mention constructor name in instance mangling
        for typeIndex <> fromString "." <> fromString (show constructorIndex)
      Type2.Bool -> fromString "Hazy.Bool"
      Type2.Char -> fromString "Hazy.Char"
      Type2.ST -> fromString "Hazy.ST"
      Type2.IO -> fromString "Hazy.IO"
      Type2.Ptr -> fromString "Hazy.Ptr"
      Type2.Pointer -> fromString "Hazy.Pointer"
      Type2.FunPtr -> fromString "Hazy.FunPtr"
      Type2.Int8 -> fromString "Hazy.Int8"
      Type2.Int16 -> fromString "Hazy.Int16"
      Type2.Int32 -> fromString "Hazy.Int32"
      Type2.Int64 -> fromString "Hazy.Int64"
      Type2.Word -> fromString "Hazy.Word"
      Type2.Word8 -> fromString "Hazy.Word8"
      Type2.Word16 -> fromString "Hazy.Word16"
      Type2.Word32 -> fromString "Hazy.Word32"
      Type2.Word64 -> fromString "Hazy.Word64"
      Type2.RealWorld -> fromString "Hazy.RealWorld"
      Type2.AnonymousForall -> fromString "Hazy.Newtype"
      Type2.AnonymousExists -> fromString "Hazy.Exists"
      Type2.Parameters count -> fromString ("Hazy.Parameters" ++ show count)
      Type2.Arrow -> fromString "(->)"
      Type2.List -> fromString "[]"
      Type2.NonEmpty -> fromString "NonEmpty"
      Type2.Tuple n -> mconcat [fromString "(", mconcat $ replicate n $ fromString ",", fromString ")"]
      Type2.Integer -> fromString "Hazy.Integer"
      Type2.Int -> fromString "Hazy.Int"
      Type2.Ordering -> fromString "Hazy.Ordering"
      Type2.Ratio -> fromString "Hazy.Ratio"
      Type2.Float -> fromString "Hazy.Float"
      Type2.Double -> fromString "Hazy.Double"
      Type2.UnboxedInt -> fromString "Hazy.Int#"
      Type2.UnboxedDouble -> fromString "Hazy.Double#"
      Type2.Num -> fromString "Hazy.Num"
      Type2.Enum -> fromString "Hazy.Enum"
      Type2.Bounded -> fromString "Hazy.Bounded"
      Type2.Eq -> fromString "Hazy.Eq"
      Type2.Ord -> fromString "Hazy.Ord"
      Type2.Real -> fromString "Hazy.Real"
      Type2.Integral -> fromString "Hazy.Integral"
      Type2.Ix -> fromString "Hazy.Ix"
      Type2.Fractional -> fromString "Hazy.Fractional"
      Type2.Floating -> fromString "Hazy.Floating"
      Type2.RealFrac -> fromString "Hazy.RealFrac"
      Type2.RealFloat -> fromString "Hazy.RealFloat"
      Type2.Functor -> fromString "Hazy.Functor"
      Type2.Foldable -> fromString "Hazy.Foldable"
      Type2.Traversable -> fromString "Hazy.Traversable"
      Type2.Applicative -> fromString "Hazy.Applicative"
      Type2.Monad -> fromString "Hazy.Monad"
      Type2.MonadFail -> fromString "Hazy.MonadFail"
      Type2.Semigroup -> fromString "Hazy.Semigroup"
      Type2.Monoid -> fromString "Hazy.Monoid"
      Type2.Show -> fromString "Hazy.Show"
      Type2.Read -> fromString "Hazy.Read"
      Type2.Lazy -> fromString "Hazy.Lazy"
      Type2.Strict -> fromString "Hazy.Strict"
      Type2.Every -> fromString "Hazy.Every"
      Type2.Boxed -> fromString "Hazy.Boxed"
      Type2.RawInt -> fromString "Hazy.RawInt"
      Type2.RawDouble -> fromString "Hazy.RawDouble"
      Type2.NoFields -> fromString "Hazy.NoFields"
      Type2.Fields -> fromString "Hazy.Fields"
      Type2.Kept -> fromString "Hazy.Kept"
      Type2.RegionJoin -> fromString "Hazy.RegionJoin"
      Type2.RegionMeet -> fromString "Hazy.RegionMeet"
      Type2.RegionXor -> fromString "Hazy.RegionXor"
      Type2.RegionNot -> fromString "Hazy.RegionNot"
      Type2.STArrow -> fromString "Hazy.STArrow"
      Type2.RegionNone -> fromString "Hazy.RegionNone"
      Type2.RegionAll -> fromString "Hazy.RegionAll"
      Type2.MultiplicityOne -> fromString "Hazy.One"
      Type2.MultiplicityMany -> fromString "Hazy.Many"
      Type2.MultiplicityJoin -> fromString "Hazy.MultMul"
      Type2.MultiplicityMeet -> fromString "Hazy.MultMin"
      Type2.MultiplicityXor -> fromString "Hazy.MultXor"
      Type2.MultiplicityNot -> fromString "Hazy.MultNot"
    qualify :: FullyQualifiedConstructorIdentifier -> Builder
    qualify (Local :.. root :.=. name) =
      mconcat
        [ fromText (runConstructorIdentifier root),
          fromString ".",
          fromText (runConstructorIdentifier name)
        ]
    qualify (path :. next :.. root :.=. name) =
      mconcat
        [ fromText (runConstructorIdentifier next),
          fromString ".",
          qualify (path :.. root :.=. name)
        ]

-- |
-- Where the source of a module is, under some directory.
pathSys :: FullQualifiers -> FilePath
pathSys = foldr1 (</>) . fmap unpack . path'

-- |
-- Where the source of a module is, as a package lists it, whatever system
-- the package was made on.
pathListed :: FullQualifiers -> Text
pathListed = foldr1 (\x y -> x <> pack "/" <> y) . path'

path' :: FullQualifiers -> NonEmpty Text
path' (root :.. head) = go (runConstructorIdentifier head :| []) root
  where
    go result Local = result
    go result (root :. head) =
      go (NonEmpty.cons (runConstructorIdentifier head) result) root

-- |
-- The names that are made up for values, in the order they are used.
unique :: [Text]
unique = names
