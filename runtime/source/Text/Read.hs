module Text.Read
  ( Read (..),
    ReadS,
    reads,
    read,
    readParen,
    lex,
    module Text.ParserCombinators.ReadPrec,
    Lexeme (..),
    lexP,
    parens,
    readListDefault,
    readListPrecDefault,
    readEither,
    readMaybe,
  )
where

import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, lexLitChar)
import Text.ParserCombinators.ReadPrec (Prec, ReadPrec, choice, get, lift, look, minPrec, pfail, prec, readP_to_Prec, readPrec_to_P, readPrec_to_S, readS_to_Prec, reset, step, (+++), (<++))
import Text.Read.Lex (Lexeme (..))
import qualified Text.Read.Lex as Lex
import Numeric (lexDigits)

type ReadS a = String -> [(a, String)]

reads :: (Read a) => ReadS a
reads = readsPrec 0

read :: (Read a) => String -> a
read s = case [x | (x, t) <- reads s, ("", "") <- lex t] of
  [x] -> x
  [] -> error "Prelude.read: no parse"
  _ -> error "Prelude.read: ambiguous parse"

readParen :: Bool -> ReadS a -> ReadS a
readParen b g = if b then mandatory else optional
  where
    optional r = g r ++ mandatory r
    mandatory r =
      [ (x, u)
      | ("(", s) <- lex r,
        (x, t) <- optional s,
        (")", u) <- lex t
      ]

lex :: ReadS String
lex "" = [("", "")]
lex (c : s)
  | isSpace c = lex (dropWhile isSpace s)
lex ('\'' : s) =
  [ ('\'' : ch ++ "'", t)
  | (ch, '\'' : t) <- lexLitChar s,
    ch /= "'"
  ]
lex ('"' : s) = [('"' : str, t) | (str, t) <- lexString s]
  where
    lexString ('"' : s) = [("\"", s)]
    lexString s =
      [ (ch ++ str, u)
      | (ch, t) <- lexStrItem s,
        (str, u) <- lexString t
      ]

    lexStrItem ('\\' : '&' : s) = [("\\&", s)]
    lexStrItem ('\\' : c : s)
      | isSpace c =
          [ ("\\&", t)
          | '\\' : t <-
              [dropWhile isSpace s]
          ]
    lexStrItem s = lexLitChar s
lex (c : s)
  | isSingle c = [([c], s)]
  | isSym c = [(c : sym, t) | (sym, t) <- [span isSym s]]
  | isAlpha c = [(c : nam, t) | (nam, t) <- [span isIdChar s]]
  | isDigit c =
      [ (c : ds ++ fe, t)
      | (ds, s) <- [span isDigit s],
        (fe, t) <- lexFracExp s
      ]
  | otherwise = []
  where
    isSingle c = c `elem` ",;()[]{}_`"
    isSym c = c `elem` "!@#$%&*+./<=>?\\^|:-~"
    isIdChar c = isAlphaNum c || c `elem` "_'"

    lexFracExp ('.' : c : cs)
      | isDigit c =
          [ ('.' : ds ++ e, u)
          | (ds, t) <- lexDigits (c : cs),
            (e, u) <- lexExp t
          ]
    lexFracExp s = lexExp s

    lexExp (e : s)
      | e `elem` "eE" =
          [ (e : c : ds, u)
          | (c : t) <- [s],
            c `elem` "+-",
            (ds, u) <- lexDigits t
          ]
            ++ [(e : ds, t) | (ds, t) <- lexDigits s]
    lexExp s = [("", s)]

-- | The next word.
lexP :: ReadPrec Lexeme
lexP = lift Lex.lex

-- | In any number of brackets, or none; what is in them is read at no
-- precedence.
parens :: ReadPrec a -> ReadPrec a
parens p = optional
  where
    optional = p +++ mandatory
    mandatory = do
      open <- lexP
      case open of
        Punc "(" -> pure ()
        _ -> pfail
      x <- reset optional
      close <- lexP
      case close of
        Punc ")" -> pure x
        _ -> pfail

-- The class here has no readPrec of its own, so a list is read as the
-- class reads one.
readListDefault :: (Read a) => ReadS [a]
readListDefault = readList

readListPrecDefault :: (Read a) => ReadPrec [a]
readListPrecDefault = readS_to_Prec (\_ -> readList)

readEither :: (Read a) => String -> Either String a
readEither text = case [value | (value, rest) <- reads text, all isSpace rest] of
  [value] -> Right value
  [] -> Left "Prelude.read: no parse"
  _ -> Left "Prelude.read: ambiguous parse"

readMaybe :: (Read a) => String -> Maybe a
readMaybe text = case readEither text of
  Right value -> Just value
  Left _ -> Nothing
