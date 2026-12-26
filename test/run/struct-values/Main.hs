{-# LANGUAGE MagicHash, StructDeclarations #-}
-- An unboxed struct is its fields, side by side, wherever a value can be:
-- given to a function and given by one, held by a closure, by a thunk, by
-- data and by another struct. Some fields are boxed and some are not.
import Data.Kind
import GHC.Exts

struct# Vec = Vec {vx :: Double#, vy :: Double#}

struct# Span = Span {from :: Int#, label :: String, to :: Int#}

-- One inside another, twice, and beside what is boxed.
struct# Line = Line {start :: Vec, note :: String, end :: Vec, width :: Int#}

-- One with a variable, for what is boxed, one with a strict field, one with
-- one field and one with none.
struct# Two a = Two a !Int

struct# One = One Int#

struct# None = None

data Shape = Dot !Vec | Stroke String !Line Int | Empty

plus :: !Vec -> !Vec -> Vec
plus (Vec a b) (Vec c d) = Vec (a +## c) (b +## d)

showVec :: !Vec -> String
showVec (Vec x y) = show (boxDouble x, boxDouble y)

showSpan :: !Span -> String
showSpan s = label s ++ show (boxInt (from s), boxInt (to s))

line :: String -> Line
line name = Line (Vec 1.0## 2.0##) name (Vec 3.0## 4.0##) 5#

flipped :: !Line -> Line
flipped l@(Line a _ b _) = l {start = b, end = a, note = '~' : note l}

showLine :: !Line -> String
showLine (Line a name b w) = name ++ showVec a ++ showVec b ++ show (boxInt w)

shape :: Shape -> String
shape (Dot v) = "dot " ++ showVec v
shape (Stroke s l n) = s ++ showLine (flipped l) ++ show n
shape Empty = "empty"

grow :: Shape -> Shape
grow (Dot v) = Dot (plus v v)
grow (Stroke s l n) = Stroke (s ++ "!") (l {width = width l +# 1#}) (n + 1)
grow Empty = Dot (Vec 0.5## 0.5##)

-- Held by a function, and by a thunk.
shifted :: !Vec -> [Double] -> [String]
shifted by = map (\x -> showVec (plus by (Vec (unboxDouble x) 0.0##)))

later :: !Vec -> String -> (String, Int)
later v name = (name ++ showVec v, length (showVec v))

-- Given by whichever way is taken, to what comes after.
pick :: Int -> !Vec -> Vec
pick n v =
  let w :: !Vec
      w = case n of
        0 -> v
        1 -> Vec 9.0## 9.0##
        _ -> pick (n - 2) (plus v v)
   in Vec (vy w) (vx w)

-- Of a function that is not known.
through :: (!Vec -> Vec) -> !Vec -> Vec
through f v = f (f v)

-- Of any representation, whichever way it is taken.
apply :: forall (r :: Representation) a (b :: TYPE r). (a -> b) -> a -> b
apply f x = f x

when' :: forall (r :: Representation) (b :: TYPE r). Bool -> (Int -> b) -> (Int -> b) -> b
when' c yes no = if c then yes 1 else no 2

two :: !(Two a) -> (a, Int)
two (Two x n) = (x, n)

swap :: a -> Int -> Two a
swap x n = Two x (n * 2)

one :: !One -> One
one (One n) = One (n *# n)

none :: !None -> !Int# -> Int#
none None n = n

nones :: Int -> None
nones 0 = None
nones n = nones (n - 1)

unwrap :: !One -> Int
unwrap (One n) = boxInt n

-- Many of them, so that some of the words are not in registers.
many :: !Vec -> !Line -> Int -> !Span -> !Vec -> String
many a l n s b = showVec (plus a b) ++ showLine l ++ show n ++ showSpan s

main :: IO ()
main = do
  putStrLn (showVec (plus (Vec 1.0## 2.0##) (Vec 0.5## 0.25##)))
  putStrLn (showSpan Span {to = 9#, from = 3#, label = "span"})
  putStrLn (showLine (flipped (line "l")))
  mapM_ (putStrLn . shape) (concatMap (\s -> [s, grow s, grow (grow s)]) [Dot (Vec 1.0## 1.5##), Stroke "s" (line "t") 1, Empty])
  mapM_ putStrLn (shifted (Vec 1.0## 1.0##) [1, 2])
  let (text, size) = later (Vec 0.0## 1.0##) "later"
  putStrLn (text ++ text ++ show size)
  mapM_ (\n -> putStrLn (showVec (pick n (Vec 1.0## 2.0##)))) [0 .. 4]
  putStrLn (showVec (through (plus (Vec 1.0## 1.0##)) (Vec 0.0## 0.0##)))
  putStrLn (showVec (through (\ !(Vec x y) -> Vec y (negateDouble# x)) (Vec 1.0## 2.0##)))
  putStrLn (showLine (apply line "applied"))
  putStrLn (showLine (when' True (\n -> line (show n)) (\_ -> line "no")))
  print (two (swap "two" 4), two (apply (\x -> Two x 3) 'c'))
  print (unwrap (one (one (One 3#))), boxInt (none (nones 3) 4#))
  putStrLn (many (Vec 1.0## 1.0##) (line "m") 7 (Span 1# "s" 2#) (Vec 2.0## 2.0##))
  let make :: Int -> (!Int# -> String -> !Int# -> Span) -> String
      make k f = showSpan (f (unboxInt k) "made" 0#)
  putStrLn (make 4 (\ !a b !c -> Span a b c))
  case line "case" of
    Line {start = Vec x _, end = Vec _ y, note} -> print (boxDouble x, boxDouble y, note)
