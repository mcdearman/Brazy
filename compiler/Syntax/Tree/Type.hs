{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Parser syntax tree for types
module Syntax.Tree.Type where

import Data.Foldable (toList)
import Data.List (intersperse)
import qualified Data.Strict.Vector2 as Strict (Vector2, fromList'')
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Vector.Strict as Strict.Vector
import Syntax.FreeVariables (FreeTypeVariables (..))
import Syntax.Parser
  ( Parser,
    bang,
    asum,
    betweenBrackets,
    betweenParens,
    optional,
    position,
    sepByComma,
    some,
    token,
    token',
    try,
    (<**>),
    (<|>),
  )
import qualified Syntax.Lexer as Lexer (Lexeme (CloseRegionArrow, LinearArrow, Multiplying, OpenRegionArrow))
import Syntax.Position (Position)
import Syntax.Printer (Printed)
import qualified Syntax.Printer as Printer
import Syntax.Tree.Marked (Marked ((:@)))
import qualified Syntax.Variable as Variable (parseTypeOperator, parseTypeVariable)
import qualified Syntax.Tree.Marked as Marked
import {-# SOURCE #-} Syntax.Tree.Scheme (Scheme)
import {-# SOURCE #-} qualified Syntax.Tree.Scheme as Scheme
import {-# SOURCE #-} Syntax.Tree.TypeInfix (Infix)
import {-# SOURCE #-} qualified Syntax.Tree.TypeInfix as TypeInfix
import Prelude hiding (head, print, tail)

data Type position
  = -- |
    -- > x
    Variable
      { startPosition :: !position,
        variable :: !(Marked.VariableIdentifier position)
      }
  | -- |
    -- > C
    Constructor
      { startPosition :: !position,
        constructor :: !(Marked.QualifiedConstructorIdentifier position)
      }
  | -- |
    -- > ()
    Unit
      { startPosition :: !position
      }
  | -- |
    -- > (->)
    Arrow
      { startPosition :: !position
      }
  | -- |
    -- > []
    Listing
      { startPosition :: !position
      }
  | -- |
    -- > (,,)
    Tupling
      { startPosition :: !position,
        count :: !Int
      }
  | -- |
    -- > [t]
    List
      { startPosition :: !position,
        element :: !(Type position)
      }
  | -- |
    -- > (t, t)
    Tuple
      { startPosition :: !position,
        elements :: !(Strict.Vector2 (Type position))
      }
  | -- |
    -- > t t
    Call
      { startPosition :: !position,
        function :: !(Type position),
        argument :: !(Type position)
      }
  | -- |
    -- > t -> t
    -- > t %1 -> t
    -- > t %m -> t
    --
    -- A function. Where the @LinearTypes@ extension is on, a multiplicity
    -- may be written on the arrow: one written @%1 ->@ is linear, and uses
    -- its parameter exactly once.
    Function
      { startPosition :: !position,
        parameter :: !(Type position),
        operatorPosition :: !position,
        multiplicity :: !(Maybe (Multiplicity position)),
        result :: !(Type position)
      }
  | -- |
    -- > !t -> t
    StrictFunction
      { startPosition :: !position,
        parameter :: !(Type position),
        operatorPosition :: !position,
        multiplicity :: !(Maybe (Multiplicity position)),
        result :: !(Type position)
      }
  | -- |
    -- > t -[t]> t
    --
    -- An ST arrow, where the @Regions@ extension is on: @a -[s]> b@ is
    -- @a -> ST s b@, a function whose result is an action in the region
    -- @s@.
    RegionFunction
      { startPosition :: !position,
        parameter :: !(Type position),
        operatorPosition :: !position,
        region :: !(Type position),
        result :: !(Type position)
      }
  | -- |
    -- > (forall a. t) -> t
    -- > (forall a. C a => t) -> t
    -- > ~!s t -> t
    --
    -- A function whose parameter has a scheme of its own, or a levity
    -- written for it.
    SchemeFunction
      { startPosition :: !position,
        parameterScheme :: !(Scheme position),
        operatorPosition :: !position,
        multiplicity :: !(Maybe (Multiplicity position)),
        result :: !(Type position)
      }
  | -- |
    -- > forall a. t
    -- > (forall a. C a => t)
    --
    -- A type with a @forall@ of its own, where a type goes: after an arrow,
    -- or in brackets as what a type is given, as in @[forall a. a -> a]@.
    Quantified
      { startPosition :: !position,
        scheme :: !(Scheme position)
      }
  | -- |
    -- > newtype (forall a. t)
    -- > newtype (exists a. t)
    --
    -- An anonymous newtype, as QML's quantified types are: a type of its
    -- own around what it holds, which is made and taken apart by saying
    -- @newtype@, never by itself. What it holds is any type; one with a
    -- forall is first-class polymorphism, and one with an @exists@ hides
    -- the types it names. An existential's inner type is a 'Quantified'.
    Anonymous
      { startPosition :: !position,
        existential :: !Bool,
        inner :: !(Type position)
      }
  | -- |
    -- > (x :: a, y :: !b). t
    --
    -- What a scheme that names parameters gives, under @SchemeParameters@:
    -- so many parameters, given all at once, and then what is given for
    -- them. What is inside is the function it would be if the parameters
    -- were written with arrows, @a -> !b -> t@, and its first so many arrows
    -- are the parameters. It is never written as it is: the parser makes it
    -- from a context that names parameters (see "Syntax.Tree.Scheme").
    Parameters
      { startPosition :: !position,
        count :: !Int,
        inner :: !(Type position)
      }
  | -- |
    -- > 'C
    Lifted
      { startPosition :: !position,
        lifted :: !(Marked.QualifiedConstructor position)
      }
  | -- |
    -- > '(:)
    LiftedCons
      { startPosition :: !position
      }
  | -- |
    -- > '[t]
    LiftedList
      { startPosition :: !position,
        items :: !(Strict.Vector (Type position))
      }
  | -- |
    -- > t ':+ t
    Infix
      { startPosition :: !position,
        left :: !(Type position),
        operator :: !(Marked.QualifiedConstructor position),
        right :: !(Infix position)
      }
  | -- |
    -- > t ': t
    InfixCons
      { startPosition :: !position,
        head :: !(Type position),
        operatorPosition :: !position,
        tail :: !(Infix position)
      }
  | -- |
    -- > t :+: t
    -- > t + t
    Operator
      { startPosition :: !position,
        left :: !(Type position),
        typeOperator :: !(Marked.QualifiedConstructorIdentifier position),
        right :: !(Infix position)
      }
  | -- |
    -- > type t
    Type
      { startPosition :: !position,
        universe :: !(Type position)
      }
  | -- |
    -- > *
    Star
      { startPosition :: !position
      }
  deriving (Show)

instance FreeTypeVariables Type where
  freeTypeVariables = \case
    Variable {variable} -> [variable]
    Constructor {} -> []
    Unit {} -> []
    Arrow {} -> []
    Listing {} -> []
    Tupling {} -> []
    List {element} -> freeTypeVariables element
    Tuple {elements} -> concatMap freeTypeVariables elements
    Call {function, argument} -> freeTypeVariables function ++ freeTypeVariables argument
    Function {parameter, multiplicity, result} ->
      freeTypeVariables parameter ++ freeMultiplicityVariables multiplicity ++ freeTypeVariables result
    StrictFunction {parameter, multiplicity, result} ->
      freeTypeVariables parameter ++ freeMultiplicityVariables multiplicity ++ freeTypeVariables result
    RegionFunction {parameter, region, result} ->
      freeTypeVariables parameter ++ freeTypeVariables region ++ freeTypeVariables result
    SchemeFunction {parameterScheme, multiplicity, result} ->
      Scheme.free parameterScheme ++ freeMultiplicityVariables multiplicity ++ freeTypeVariables result
    Quantified {scheme} -> Scheme.free scheme
    Anonymous {inner} -> freeTypeVariables inner
    Parameters {inner} -> freeTypeVariables inner
    Lifted {} -> mempty
    LiftedCons {} -> mempty
    LiftedList {items} -> foldMap freeTypeVariables items
    Infix {left, right} -> freeTypeVariables left ++ freeTypeVariables right
    Operator {left, right} -> freeTypeVariables left ++ freeTypeVariables right
    InfixCons {head, tail} -> freeTypeVariables head ++ freeTypeVariables tail
    Type {universe} -> freeTypeVariables universe
    Star {} -> []

-- |
-- A multiplicity written on an arrow.
data Multiplicity position
  = -- | @%1@, or the @⊸@ that has it.
    Linear !position
  | -- | @%m@: a multiplicity that is a type, such as @Many@, a variable or
    -- @(MultMul m n)@.
    Multiplicity !position !(Type position)
  deriving (Show)

-- |
-- The arrow of a function, with the multiplicity written on it.
parseArrow :: Parser (Maybe (Multiplicity Position))
parseArrow =
  asum
    [ Nothing <$ token "->",
      Just . Linear <$> position <* token' Lexer.LinearArrow,
      Just <$> (Multiplicity <$> position <* token' Lexer.Multiplying <*> parse3 <* token "->")
    ]

printArrow :: Maybe (Multiplicity unit) -> Printed
printArrow = \case
  Nothing -> Printer.token "->"
  Just Linear {} -> Printer.token' Lexer.LinearArrow
  Just (Multiplicity _ multiplicity) -> mconcat [Printer.token' Lexer.Multiplying, print3 multiplicity, Printer.token "->"]

freeMultiplicityVariables :: Maybe (Multiplicity position) -> [Marked.VariableIdentifier position]
freeMultiplicityVariables = \case
  Just (Multiplicity _ multiplicity) -> freeTypeVariables multiplicity
  _ -> []

-- type
parse :: Parser (Type Position)
parse =
  asum
    [ quantified <$> position <*> Scheme.parseForall,
      position <**> try (strictFunction <$ bang <*> parse3 <*> position <*> parseArrow) <*> parse,
      position
        <**> try (schemeFunction <$> (betweenParens Scheme.parseQuantified <|> Scheme.parseLevity) <*> position <*> parseArrow)
        <*> parse,
      arrow <$> parse1 <*> position <*> optional (asum [plainArrow <$> parseArrow <*> parse, Right <$> regionArrow])
    ]
  where
    quantified startPosition scheme = Quantified {startPosition, scheme}
    strictFunction parameter operatorPosition multiplicity startPosition result =
      StrictFunction {startPosition, parameter, operatorPosition, multiplicity, result}
    schemeFunction parameterScheme operatorPosition multiplicity startPosition result =
      SchemeFunction {startPosition, parameterScheme, operatorPosition, multiplicity, result}
    regionArrow = (,) <$> (token' Lexer.OpenRegionArrow *> parse <* token' Lexer.CloseRegionArrow) <*> parse
    plainArrow multiplicity result = Left (multiplicity, result)
    arrow typex _ Nothing = typex
    arrow parameter operatorPosition (Just (Left (multiplicity, result))) =
      Function
        { startPosition = startPosition parameter,
          parameter,
          operatorPosition,
          multiplicity,
          result
        }
    arrow parameter operatorPosition (Just (Right (region, result))) =
      RegionFunction
        { startPosition = startPosition parameter,
          parameter,
          operatorPosition,
          region,
          result
        }

print :: Type unit -> Printed
print = \case
  StrictFunction {parameter, multiplicity, result} -> mconcat [Printer.token "!", print3 parameter, printArrow multiplicity, print result]
  SchemeFunction {parameterScheme, multiplicity, result} -> mconcat [Scheme.printParameter parameterScheme, printArrow multiplicity, print result]
  Quantified {scheme} -> Scheme.printParameter scheme
  Parameters {count, inner} -> printParameters count inner
  RegionFunction {parameter, region, result} ->
    mconcat [print1 parameter, Printer.token' Lexer.OpenRegionArrow, print region, Printer.token' Lexer.CloseRegionArrow, print result]
  Function {parameter, multiplicity, result} -> mconcat [print1 parameter, printArrow multiplicity, print result]
  typex -> print1 typex

-- |
-- The parameters a scheme names and what is given for them, as a context
-- of parameters is written. Their names are not kept, so each is @_@.
printParameters :: Int -> Type unit -> Printed
printParameters count inner = go count [] inner
  where
    go 0 given result =
      mconcat
        [ Printer.token "(",
          mconcat (intersperse (Printer.token ",") (reverse given)),
          Printer.token ")",
          Printer.token ".",
          print result
        ]
    go left given typex = case typex of
      Function {parameter, result} -> go (left - 1) (named (print parameter) : given) result
      StrictFunction {parameter, result} -> go (left - 1) (named (Printer.token "!" <> print3 parameter) : given) result
      SchemeFunction {parameterScheme, result} -> go (left - 1) (named (Scheme.printParameter parameterScheme) : given) result
      result -> go 0 given result
    named parameter = mconcat [Printer.token "_", Printer.token "::", parameter]

-- infixed
parse1 :: Parser (Type Position)
parse1 = TypeInfix.toType <$> TypeInfix.parse

print1 :: Type unit -> Printed
print1 = \case
  Infix {left, operator, right} -> mconcat [print2 left, Marked.printOperator operator, TypeInfix.print right]
  Operator {left, typeOperator, right} -> mconcat [print2 left, Marked.print typeOperator, TypeInfix.print right]
  InfixCons {head, tail} -> mconcat [print2 head, Printer.token ":", TypeInfix.print tail]
  typex -> print2 typex

-- btype
parse2 :: Parser (Type Position)
parse2 = typex <$ token "type" <*> position <*> parse3 <|> foldl1 call <$> some parse3
  where
    typex startPosition universe = Type {startPosition, universe}
    call function argument = Call {startPosition = startPosition function, function, argument}

print2 :: Type unit -> Printed
print2 = \case
  Anonymous {existential = True, inner = Quantified {scheme}} ->
    mconcat [Printer.token "newtype", Printer.token "(", Scheme.printExists scheme, Printer.token ")"]
  Anonymous {inner} -> mconcat [Printer.token "newtype", print3 inner]
  Type {universe} -> mconcat [Printer.token "type", print3 universe]
  Call {function, argument} -> mconcat [print2 function, print3 argument]
  typex -> print3 typex

-- atype
parse3 :: Parser (Type Position)
parse3 =
  asum
    [ variable <$> ((:@) <$> position <*> Variable.parseTypeVariable),
      constructor <$> Marked.parse,
      -- A type operator written alone, in brackets.
      constructor <$> try (betweenParens ((:@) <$> position <*> Variable.parseTypeOperator)),
      unit <$> position <* try (betweenParens (pure ())),
      -- A scheme with a context and no forall, in brackets. One with a
      -- forall is a type 'parse' takes, in brackets as any type may be.
      quantified <$> position <*> try (betweenParens Scheme.parseConstrained),
      arrow <$> position <* try (betweenParens (token "->")),
      tuple <$> position <*> betweenParens (Left <$> some (token ",") <|> Right <$> sepByComma parse),
      listing <$> position <* try (betweenBrackets (pure ())),
      list <$> position <*> betweenBrackets parse,
      star <$> position <* token "*",
      anonymous <$> position <* token "newtype" <*> asum [try (betweenParens existential), (,) False <$> parse3],
      try $
        token "'"
          *> asum
            [ lifted <$> Marked.parseLiteral,
              liftedCons <$> position <* betweenParens (token ":"),
              liftedList <$> position <*> betweenBrackets (Strict.Vector.fromList <$> sepByComma parse)
            ]
    ]
  where
    variable variable@(startPosition :@ _) = Variable {startPosition, variable}
    constructor constructor@(startPosition :@ _) = Constructor {startPosition, constructor}
    unit startPosition = Unit {startPosition}
    arrow startPosition = Arrow {startPosition}
    list startPosition element = List {startPosition, element}
    lifted lifted@(startPosition :@ _) = Lifted {startPosition, lifted}
    liftedList startPosition items = LiftedList {startPosition, items}
    listing startPosition = Listing {startPosition}
    liftedCons startPosition = LiftedCons {startPosition}
    tuple startPosition (Left tupling) = Tupling {startPosition, count = length tupling}
    tuple startPosition (Right []) = Unit {startPosition}
    tuple _ (Right [e]) = e
    tuple startPosition (Right (e : e1 : es)) = Tuple {startPosition, elements = Strict.fromList'' e e1 es}
    star startPosition = Star {startPosition}
    quantified startPosition scheme = Quantified {startPosition, scheme}
    anonymous startPosition (existential, inner) = Anonymous {startPosition, existential, inner}
    existential = (,) True <$> (quantified <$> position <*> Scheme.parseExists)

print3 :: Type unit -> Printed
print3 = \case
  Variable {variable} -> Marked.print variable
  Constructor {constructor} -> Marked.print constructor
  Unit {} -> mconcat [Printer.token "(", Printer.token ")"]
  Arrow {} -> mconcat [Printer.token "(", Printer.token "->", Printer.token ")"]
  Tuple {elements} -> mconcat [Printer.token "(", interleave (toList elements), Printer.token ")"]
  Tupling {count} ->
    mconcat $ [Printer.token "(", mconcat $ replicate count (Printer.token ","), Printer.token ")"]
  List {element} -> mconcat [Printer.token "[", print element, Printer.token "]"]
  Listing {} -> mconcat [Printer.token "[", Printer.token "]"]
  Lifted {lifted} -> mconcat [Printer.token "'", Marked.printLiteral lifted]
  LiftedCons {} -> mconcat [Printer.token "'", Printer.token ":"]
  LiftedList {items} -> mconcat [Printer.token "'", Printer.token "[", interleave (toList items), Printer.token "]"]
  Star {} -> Printer.token "*"
  typex -> mconcat [Printer.token "(", print typex, Printer.token ")"]
  where
    interleave [] = mempty
    interleave (head : tail) = print head <> foldMap ((<>) (Printer.token ",") . print) tail
