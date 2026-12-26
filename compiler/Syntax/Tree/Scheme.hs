{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A type scheme, as a type signature gives it: a type, with the variables
-- an explicit @forall@ binds, and its constraints or strictness (see
-- "Syntax.Tree.Constraints"); and its parser.
module Syntax.Tree.Scheme where

import Data.Foldable (toList)
import Data.List (intersperse)
import qualified Data.Vector.Strict as Strict
import qualified Data.Vector.Strict as Strict.Vector
import Syntax.FreeVariables (FreeTypeVariables (..))
import Syntax.Parser (Parser, asum, bang, betweenParens, empty, many, optional, position, sepByComma, token, try, (<**>), (<|>))
import qualified Syntax.Tree.Marked as Marked
import Syntax.Position (Position)
import Syntax.Printer (Printed)
import qualified Syntax.Printer as Printer
import Syntax.Tree.Marked (Marked ((:@)))
import Syntax.Variable (VariableIdentifier)
import qualified Syntax.Variable as Variable
import qualified Syntax.Tree.Constraint as Constraint
import Syntax.Tree.Constraints (Constraints (..))
import qualified Syntax.Tree.Constraints as Constraints
import Syntax.Tree.Type (Type)
import qualified Syntax.Tree.Type as Type
import Syntax.Tree.TypePattern (TypePattern)
import qualified Syntax.Tree.TypePattern as TypePattern

data Scheme position
  = -- |
    -- > forall x. C y => t
    Explicit
      { startPosition :: !position,
        parameters :: !(Strict.Vector (TypePattern position)),
        constraints :: !(Constraints position),
        result :: !(Type position)
      }
  | -- |
    -- > C x => t
    Implicit
      { startPosition :: !position,
        constraints :: !(Constraints position),
        result :: !(Type position)
      }
  deriving (Show)

mono :: Type position -> Scheme position
mono result =
  Implicit
    { startPosition = Type.startPosition result,
      constraints = Constraints.Lazy,
      result
    }

-- |
-- What a constructor holds, as it is written: a type with a forall of its
-- own, in brackets, is held as that scheme, as in @T (forall a. a -> a)@.
held :: Scheme position -> Scheme position
held = \case
  Implicit {constraints = Lazy, result = Type.Quantified {scheme}} -> held scheme
  scheme -> scheme

parse :: Parser (Scheme Position)
parse =
  parseWith scheme (optional forallx) Nothing Type.parse Type.parse3

-- |
-- A scheme that is more than a type, as the parameter of a function may
-- have in brackets: one with a @forall@, or with a context.
parseQuantified :: Parser (Scheme Position)
parseQuantified = parseForall <|> parseConstrained

-- |
-- A scheme with a @forall@, as a type may be where it is not the whole of
-- a signature: @forall a. a -> a@.
parseForall :: Parser (Scheme Position)
parseForall = do
  startPosition <- position
  parameters <- forallx
  parseWith (const (scheme startPosition)) (pure (Just parameters)) (Just parameters) Type.parse Type.parse3

-- |
-- A signature's scheme, which may name parameters in its context, as
-- Freddy proposed:
--
-- > forall a. (Num a, x :: a, y :: a). a
--
-- A named parameter is a parameter of the function, before any its type
-- has, so the scheme is that of a function of them: here
-- @forall a. Num a => a -> a -> a@. Each is given as its own scheme says,
-- so @(x :: !Int)@ is given evaluated and @(f :: forall b. b -> b)@ is a
-- polymorphic parameter. Their names are given back, for the definition to
-- bind. The context ends with @.@, as Freddy wrote it, or with @=>@.
parseNamed :: Parser (Scheme Position, Strict.Vector (Marked VariableIdentifier Position))
parseNamed = asum [try named, (\scheme -> (scheme, Strict.Vector.empty)) <$> parse]
  where
    named = do
      startPosition <- position
      parameters <- optional forallx
      items <- betweenParens (sepByComma item)
      let required = [constraint | Left constraint <- items]
          given = [parameter | Right parameter <- items]
      if null given
        then empty
        else do
          token "." <|> token "=>"
          result <- Type.parse
          let constraints
                | null required = Lazy
                | otherwise = Constraints (Strict.Vector.fromList required)
              typex = foldr function result given
          pure (scheme startPosition parameters constraints typex, Strict.Vector.fromList (fst <$> given))
    item = asum [Right <$> ((,) <$> try (Marked.parse <* token "::") <*> parse), Left <$> Constraint.parse]
    function (at :@ _, parameterScheme) result = case parameterScheme of
      Implicit {constraints = Lazy, result = parameter} ->
        Type.Function
          { startPosition = Type.startPosition parameter,
            parameter,
            operatorPosition = Type.startPosition parameter,
            multiplicity = Nothing,
            result
          }
      _ ->
        Type.SchemeFunction
          { startPosition = at,
            parameterScheme,
            operatorPosition = at,
            multiplicity = Nothing,
            result
          }

-- |
-- What an anonymous newtype that hides types holds: @exists a. t@. Nothing
-- can be required of what it hides.
parseExists :: Parser (Scheme Position)
parseExists = make <$> position <* token "exists" <*> (Strict.Vector.fromList <$> many TypePattern.parse) <* token "." <*> Type.parse
  where
    make startPosition parameters result = Explicit {startPosition, parameters, constraints = Lazy, result}

-- |
-- An existential as it is written, with @exists@.
printExists :: Scheme unit -> Printed
printExists = \case
  Explicit {parameters, result} ->
    mconcat
      [ Printer.token "exists",
        foldMap (\TypePattern.TypePattern {name} -> Variable.print name) parameters,
        Printer.token ".",
        Type.print result
      ]
  Implicit {result} -> Type.print result

-- |
-- A scheme with a context and no @forall@: @Num a => a@.
parseConstrained :: Parser (Scheme Position)
parseConstrained =
  asum
    [ let constraints = Constraints <$> betweenParens elements <* token "=>"
            where
              elements = Strict.Vector.fromList <$> sepByComma Constraint.parse
       in try (scheme <$> position <*> pure Nothing <*> constraints) <*> Type.parse,
      let constraint = Constraints . Strict.Vector.singleton <$> Constraint.parse <* token "=>"
       in try (scheme <$> position <*> pure Nothing <*> constraint) <*> Type.parse
    ]

-- |
-- A type at a levity written for it, as the parameter of a function may be.
--
-- > ~!s t
parseLevity :: Parser (Scheme Position)
parseLevity = make <$> position <* token "~!" <*> Type.parse3 <*> Type.parse3
  where
    make startPosition levity result = scheme startPosition Nothing Value {levity} result

scheme :: Position -> Maybe (Strict.Vector (TypePattern Position)) -> Constraints Position -> Type Position -> Scheme Position
scheme startPosition (Just parameters) constraints result =
  Explicit
    { startPosition,
      parameters,
      constraints,
      result
    }
scheme startPosition Nothing constraints result =
  Implicit
    { startPosition,
      constraints,
      result
    }

forallx :: Parser (Strict.Vector (TypePattern Position))
forallx = token "forall" *> (Strict.Vector.fromList <$> many TypePattern.parse) <* token "."

-- |
-- The type variables a scheme uses that it does not bind itself.
free :: Scheme position -> [Marked VariableIdentifier position]
free = \case
  Explicit {parameters, constraints, result} ->
    filter
      (\(_ :@ name) -> name `notElem` fmap TypePattern.name parameters)
      (freeTypeVariables constraints ++ freeTypeVariables result)
  Implicit {constraints, result} -> freeTypeVariables constraints ++ freeTypeVariables result

-- |
-- A scheme as the parameter of a function is written.
printParameter :: Scheme unit -> Printed
printParameter = \case
  Implicit {constraints = Value {levity}, result} ->
    mconcat [Printer.token "~!", Type.print3 levity, Type.print3 result]
  Implicit {constraints = Strict, result} -> mconcat [Printer.token "!", Type.print3 result]
  Implicit {constraints = Lazy, result} -> Type.print3 result
  Implicit {constraints = Constraints required, result} ->
    Printer.token "(" <> context required <> Type.print result <> Printer.token ")"
  Explicit {parameters, constraints, result} ->
    mconcat
      [ Printer.token "(",
        Printer.token "forall",
        foldMap (\TypePattern.TypePattern {name} -> Variable.print name) parameters,
        Printer.token ".",
        case constraints of
          Constraints required -> context required
          Value {levity} -> Printer.token "~!" <> Type.print3 levity
          Strict -> Printer.token "!"
          Lazy -> mempty,
        Type.print result,
        Printer.token ")"
      ]
  where
    context required =
      mconcat
        [ Printer.token "(",
          mconcat (intersperse (Printer.token ",") (Constraint.print <$> toList required)),
          Printer.token ")",
          Printer.token "=>"
        ]

parseWith ::
  (Position -> parameters -> Constraints Position -> typex -> scheme) ->
  Parser parameters ->
  parameters ->
  Parser typex ->
  Parser typex ->
  Parser scheme
parseWith scheme parameters empty typex typex0 =
  asum
    [ let constraints = Constraints <$> betweenParens elements <* token "=>"
            where
              elements = Strict.Vector.fromList <$> sepByComma Constraint.parse
       in try (scheme <$> position <*> parameters <*> constraints) <*> typex,
      let constraint = Constraints <$> element <* token "=>"
            where
              element = Strict.Vector.singleton <$> Constraint.parse
       in try (scheme <$> position <*> parameters <*> constraint) <*> typex,
      try $ scheme <$> position <*> parameters <*> pure Lazy <*> typex,
      let make parameters typex position = scheme position parameters Strict typex
          body =
            asum
              [ -- A tuple is in brackets as well, and is a type.
                try $ betweenParens $ make <$> parameters <*> typex,
                make empty <$> typex0
              ]
       in position <**> (bang *> body),
      let make parameters typex levity position = scheme position parameters Value {levity} typex
          body =
            asum
              [ try $ betweenParens $ make <$> parameters <*> typex,
                make empty <$> typex0
              ]
       in position <**> (token "~!" *> (Type.parse3 <**> body))
    ]
