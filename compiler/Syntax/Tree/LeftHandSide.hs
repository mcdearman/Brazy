{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Parser syntax tree for left hand sides
module Syntax.Tree.LeftHandSide where

import Data.Foldable (toList)
import qualified Data.Strict.Vector1 as Strict (Vector1, fromList')
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Vector.Strict as Strict.Vector
import Syntax.FreeVariables (TermBindingVariables (..))
import Syntax.Parser
  ( Parser,
    asum,
    betweenParens,
    many,
    try,
  )
import Syntax.ParserCombinator (Position)
import qualified Syntax.Tree.Marked as Marked
import qualified Data.Map as Map
import qualified Syntax.Variable as Variable
import Syntax.Tree.Pattern (Pattern)
import qualified Syntax.Tree.Pattern as Pattern
import Syntax.Tree.PatternInfix (Infix)
import qualified Syntax.Tree.PatternInfix as PatternInfix

data LeftHandSide position
  = -- |
    -- > x = e
    -- > ^
    Pattern !(Pattern position)
  | -- |
    -- > f x = e
    -- > ^^^
    Prefix
      { variable :: !(Marked.Variable position),
        parameters' :: !(Strict.Vector1 (Pattern position))
      }
  | -- |
    -- > x + x = e
    -- > ^^^^^
    Binary
      { leftHandSide :: !(Infix position),
        operator :: !(Marked.Variable position),
        rightHandSide :: !(Infix position),
        parameters :: !(Strict.Vector (Pattern position))
      }
  deriving (Show)

{-# UnorderedRecords Prefix, Binary #-}

instance TermBindingVariables LeftHandSide where
  termBindingVariables = \case
    Pattern pattern -> termBindingVariables pattern
    Prefix {variable} -> [variable]
    Binary {operator} -> [operator]

-- |
-- The left hand side of a definition of something whose signature names
-- parameters, made to bind them, if it defines such a thing: they are its
-- first parameters, before any it is written with, so @f = x + y@ under
-- @f :: forall a. (Num a, x :: a, y :: a). a@ is @f x y = x + y@. They are
-- in scope in the whole definition, guards and @where@ included, as any
-- parameter is.
named ::
  Map.Map Variable.Variable (Strict.Vector (Marked.Marked Variable.VariableIdentifier Position)) ->
  LeftHandSide Position ->
  Maybe (LeftHandSide Position)
named parameterised leftHandSide = do
  (variable@(_ Marked.:@ name), parameters) <- function leftHandSide
  given <- Map.lookup name parameterised
  first : rest <- pure (toList given)
  pure
    Prefix
      { variable,
        parameters' = Strict.fromList' (bound first) (fmap bound rest ++ parameters)
      }
  where
    bound (position Marked.:@ name) = Pattern.Variable {startPosition = position, variable = position Marked.:@ Variable.VariableIdentifier name}
    function = \case
      Pattern Pattern.Variable {variable} -> Just (variable, [])
      Prefix {variable, parameters'} -> Just (variable, toList parameters')
      Binary {leftHandSide, operator, rightHandSide, parameters} ->
        Just (operator, PatternInfix.toPattern leftHandSide : PatternInfix.toPattern rightHandSide : toList parameters)
      _ -> Nothing

parse :: Parser (LeftHandSide Position)
parse =
  asum
    [ parse1,
      Pattern <$> Pattern.parse
    ]

parse1 :: Parser (LeftHandSide Position)
parse1 =
  asum
    [ try (prefix <$> Marked.parseLiteral <*> Pattern.parse2) <*> many Pattern.parse2,
      try (binary <$> PatternInfix.parse <*> Marked.parseOperator <*> PatternInfix.parse),
      try (parens <$> betweenParens parse1) <*> many Pattern.parse2
    ]
  where
    prefix variable pattern patterns =
      Prefix
        { variable,
          parameters' = Strict.fromList' pattern patterns
        }
    binary leftHandSide operator rightHandSide =
      Binary
        { leftHandSide,
          operator,
          rightHandSide = rightHandSide,
          parameters = Strict.Vector.empty
        }
    parens function additional = case function of
      Prefix {variable, parameters'} ->
        Prefix
          { variable,
            parameters' = prefixes $ toList parameters' <> additional
          }
        where
          prefixes (prefix : prefixes) = Strict.fromList' prefix prefixes
          prefixes _ = error "empty prefixes"
      Binary {leftHandSide, operator, rightHandSide, parameters} ->
        Binary
          { leftHandSide,
            operator,
            rightHandSide,
            parameters = Strict.Vector.fromList $ toList parameters <> additional
          }
      Pattern {} -> error "unexpected pattern"
