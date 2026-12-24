module Main where

-- An instance derived for a type with a constructor that requires a class
-- uses the evidence a value holds for it.

-- What is required of a type the constructor hides, written out and asked
-- for in a clause.
data Showable where
  Showable :: (Show a) => a -> Showable

deriving instance Show Showable

data Some where
  Some :: (Show a) => [a] -> Maybe a -> Some
  None :: Some
  deriving (Show)

-- What the class requires in turn.
class (Show a) => Pretty a where
  pretty :: a -> String

instance Pretty Bool where
  pretty b = if b then "yes" else "no"

data Pretty' where
  Pretty' :: (Pretty a) => a -> Pretty'
  deriving (Show)

-- Required of a type the constructor gives bare: it is not required again
-- of the parameter, which nothing else holds.
data Keyed k where
  Keyed :: (Ord k, Show k) => k -> String -> Keyed k
  Plain :: Int -> Keyed k
  deriving (Show, Eq, Ord)

data Unordered = Unordered

-- And of a type it hides beside one it gives bare.
data Labelled a where
  Labelled :: (Show b) => a -> b -> Labelled a
  deriving (Show)

-- Records and operators.
data Rec where
  Rec :: (Show a) => {item :: a, count :: Int} -> Rec
  (:&) :: (Show a, Show b) => a -> b -> Rec
  deriving (Show)

main :: IO ()
main = do
  print [Showable 'x', Showable (1 :: Int), Showable [Showable ()]]
  print [Some [True] (Just False), Some "" Nothing, None]
  print (Pretty' True)
  print (Keyed 'a' "x" == Keyed 'a' "x", Keyed 'a' "x" < Keyed 'b' "x", compare (Plain 1) (Keyed 'z' ""))
  print (Plain 3 :: Keyed Unordered, Plain 3 == (Plain 3 :: Keyed Unordered))
  print (Labelled 'x' (Just ()), Labelled (Labelled () "") (-1 :: Int))
  print [Rec (Just (-1 :: Int)) 2, 'x' :& [()]]
