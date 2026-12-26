{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- The check of linear functions, where the @LinearTypes@ extension is on. A
-- function whose signature has an arrow written @a %1 -> b@ is linear in
-- that parameter: each clause has to use it exactly once, in each of its
-- branches. Nothing else is made of it: the arrow is any other arrow to the
-- rest of the compiler, so the code that is made is what it would be
-- without the @%1@.
--
-- The check is made of the syntax, before names are resolved, and is a
-- focused one. A linear parameter is used once when it is
--
-- * the whole of what a branch gives, or what a constructor is given;
-- * given to a function whose signature, in the same module, is linear in
--   that parameter, or to a parameter of the function being checked whose
--   type is such a function;
-- * taken apart by a case, in which case what its pattern names is linear
--   in turn.
--
-- A pattern of a linear parameter may take it apart with constructors and
-- literals, and has to name everything it holds. Anything else that a
-- linear name is used in is taken as a use that may be more than once, and
-- refused: a lambda, a local definition, a guard, a do block or a
-- comprehension, a record update, an operator in a chain of more than two
-- operands that are not all constructors, or a function that is not known
-- to be linear in it (one imported from another module included).
module Syntax.Linear (check) where

import Data.Foldable (toList)
import Data.Map (Map)
import qualified Data.Map as Map
import Error (linearBranches, linearPattern, linearUnused, linearUsedMore)
import Syntax.FreeVariables (termBindingVariables)
import Syntax.Position (Position, column, line)
import qualified Syntax.Tree.Alternative as Alternative
import qualified Syntax.Tree.Body as Body
import qualified Syntax.Tree.Declaration as Declaration
import qualified Syntax.Tree.Declarations as Declarations
import qualified Syntax.Tree.Expression as Expression
import qualified Syntax.Tree.ExpressionInfix as ExpressionInfix
import qualified Syntax.Tree.LeftHandSide as LeftHandSide
import Syntax.Tree.Marked (Marked ((:@)))
import qualified Syntax.Tree.Pattern as Pattern
import qualified Syntax.Tree.PatternInfix as PatternInfix
import qualified Syntax.Tree.RightHandSide as RightHandSide
import qualified Syntax.Tree.Scheme as Scheme
import qualified Syntax.Tree.Statement as Statement
import qualified Syntax.Tree.Statements as Statements
import qualified Syntax.Tree.Type as Type
import Syntax.Variable (QualifiedName (..), QualifiedVariable (..), Qualifiers (Local), Variable)
import qualified Syntax.Variable as Variable
import Prelude hiding (head, tail)

-- |
-- How a linear name is used: once, or more than once, or where it may be
-- used more than once. With where it is first used.
data Use = Use !Position !Bool

-- |
-- The linear names in scope that are used, each with how.
type Uses = Map Variable Use

-- |
-- What is known where an expression is: the linear names in scope, with
-- where each is bound, and the functions in scope whose signatures say
-- which of their parameters are linear.
data Environment = Environment
  { linears :: !(Map Variable Position),
    signatures :: !(Map Variable [Parameter])
  }

-- |
-- A parameter of a function, as its signature says: whether it is linear,
-- and, if its type is itself a function, which parameters of that are.
data Parameter = Parameter !Bool [Parameter]

-- |
-- Check a module's declarations.
check :: Declarations.Declarations Position -> ()
check declarations = case local empty declarations of
  (_, used) -> Map.foldr (\(Use _ _) rest -> rest) () used
  where
    empty = Environment {linears = Map.empty, signatures = Map.empty}

-- |
-- The parameters of a type, if it is a function.
parametersOf :: Type.Type position -> [Parameter]
parametersOf = \case
  Type.Function {parameter, result, linear} -> Parameter linear (parametersOf parameter) : parametersOf result
  Type.StrictFunction {result} -> Parameter False [] : parametersOf result
  Type.SchemeFunction {result} -> Parameter False [] : parametersOf result
  Type.RegionFunction {result} -> Parameter False [] : parametersOf result
  _ -> []

-- |
-- Whether any parameter, or a parameter of one, is linear.
anyLinear :: [Parameter] -> Bool
anyLinear = any (\(Parameter linear inner) -> linear || anyLinear inner)

once :: Uses -> Uses -> Uses
once = Map.unionWith (\(Use position _) (Use _ _) -> Use position True)

onces :: [Uses] -> Uses
onces = foldl once Map.empty

-- |
-- Uses where each may be more than once.
many :: Uses -> Uses
many = Map.map (\(Use position _) -> Use position True)

-- |
-- The branches of a case, a conditional or guards: a linear name has to be
-- used in each or in none.
branches :: [Uses] -> Uses
branches = \case
  [] -> Map.empty
  first : rest -> foldl join first rest
  where
    join left right =
      Map.mergeWithKey
        (\_ (Use position more) (Use _ more') -> Just (Use position (more || more')))
        (Map.mapWithKey missing)
        (Map.mapWithKey missing)
        left
        right
    missing name (Use position _) = linearBranches position (Variable.printLiteral' name)

-- |
-- Names that are bound, and so hide the names further out that are written
-- the same.
hide :: [Variable] -> Environment -> Environment
hide names Environment {linears, signatures} =
  Environment
    { linears = foldr Map.delete linears names,
      signatures = foldr Map.delete signatures names
    }

-- |
-- Bind what a pattern names. Where what is matched is linear, so is each
-- name, and the pattern has to keep all of what it holds.
bind :: Bool -> Pattern.Pattern Position -> Environment -> Environment
bind linear patternx environment
  | linear =
      whole patternx
        `seq` hidden
          { linears = foldr (\(position :@ name) -> Map.insert name position) (linears hidden) bound
          }
  | otherwise = hidden
  where
    bound = termBindingVariables patternx
    hidden = hide [name | _ :@ name <- bound] environment

-- |
-- Check that a pattern of something linear keeps all of it.
whole :: Pattern.Pattern Position -> ()
whole = \case
  Pattern.Variable {} -> ()
  Pattern.Constructor {patterns} -> foldr (seq . whole) () patterns
  Pattern.Record {fields} -> foldr (seq . wholeField) () fields
  Pattern.Integer {} -> ()
  Pattern.Float {} -> ()
  Pattern.NegativeInteger {} -> ()
  Pattern.NegativeFloat {} -> ()
  Pattern.Character {} -> ()
  Pattern.String {} -> ()
  Pattern.Unit {} -> ()
  Pattern.Tuple {elements} -> foldr (seq . whole) () elements
  Pattern.List {items} -> foldr (seq . whole) () items
  Pattern.Signature {patternx} -> whole patternx
  Pattern.Unwrap {patternx} -> whole patternx
  Pattern.Strict {patternx} -> whole patternx
  Pattern.Cons {head, tail} -> whole head `seq` whole tail
  Pattern.Infix {left, right} -> whole left `seq` whole (PatternInfix.toPattern right)
  Pattern.InfixCons {left, right} -> whole left `seq` whole (PatternInfix.toPattern right)
  Pattern.Wildcard {startPosition} -> linearPattern startPosition
  Pattern.At {startPosition} -> linearPattern startPosition
  Pattern.Irrefutable {startPosition} -> linearPattern startPosition

wholeField :: Pattern.Field Position -> ()
wholeField = \case
  Pattern.Field {field} -> whole field
  Pattern.Pun {} -> ()

-- |
-- The uses of the names that a scope binds linearly, which has to be
-- exactly once each, taken out of what is said of the scope further out.
close :: Environment -> Environment -> Uses -> Uses
close outer inner uses = foldr verify () bound `seq` foldr Map.delete uses bound
  where
    -- The names bound here, and not further out where they are bound at
    -- the same place.
    bound = Map.keys (Map.filterWithKey new (linears inner))
    new name position = case Map.lookup name (linears outer) of
      Just position' -> not (same position position')
      Nothing -> True
    same one other = line one == line other && column one == column other
    verify name () = case Map.lookup name uses of
      Nothing -> linearUnused (linears inner Map.! name) (Variable.printLiteral' name)
      Just (Use position True) -> linearUsedMore position (Variable.printLiteral' name)
      Just (Use _ False) -> ()

-- |
-- The declarations of a module, or of a @let@ or a @where@: what is known
-- inside them, and their uses of the linear names further out, which may
-- be more than once, since a definition may be used any number of times.
local :: Environment -> Declarations.Declarations Position -> (Environment, Uses)
local environment declarations@Declarations.Declarations {declarations = list} =
  (inside, many $ onces $ map (definition inside) $ toList list)
  where
    hidden = hide [name | _ :@ name <- termBindingVariables declarations] environment
    inside =
      hidden
        { signatures =
            foldr
              (uncurry Map.insert)
              (signatures hidden)
              [ (name, said)
              | Declaration.Annotation {termNames, annotation} <- toList list,
                let said = parametersOf (Scheme.result annotation),
                anyLinear said,
                _ :@ name <- toList termNames
              ]
        }

-- |
-- The uses in a definition, checking it if it is a function of linear
-- parameters.
definition :: Environment -> Declaration.Declaration Position -> Uses
definition environment = \case
  Declaration.Definition {leftHandSide, rightHandSide} -> case leftHandSide of
    LeftHandSide.Pattern _ -> rightSide environment rightHandSide
    LeftHandSide.Prefix {variable = _ :@ function, parameters'} -> clause function (toList parameters')
    LeftHandSide.Binary {leftHandSide = left, operator = _ :@ function, rightHandSide = right, parameters} ->
      clause function (PatternInfix.toPattern left : PatternInfix.toPattern right : toList parameters)
    where
      clause function patterns = close environment inside (rightSide inside rightHandSide)
        where
          said = Map.findWithDefault [] function (signatures environment)
          inside = foldl parameter environment (zip patterns (map Just said ++ repeat Nothing))
          -- A parameter whose type is a function linear in something is
          -- known by its signature, as a function of the module is.
          parameter known (patternx, given) = case given of
            Just (Parameter linear inner) ->
              let bound = bind linear patternx known
               in case patternx of
                    Pattern.Variable {variable = _ :@ name}
                      | anyLinear inner -> bound {signatures = Map.insert name inner (signatures bound)}
                    _ -> bound
            Nothing -> bind False patternx known
  _ -> Map.empty

rightSide :: Environment -> RightHandSide.RightHandSide Position -> Uses
rightSide environment RightHandSide.RightHandSide {body, declarations} =
  once declared (bodyUses inside body)
  where
    (inside, declared) = local environment declarations

bodyUses :: Environment -> Body.Body Position -> Uses
bodyUses environment = \case
  Body.Body {expression} -> uses environment expression
  Body.Guards {statements} -> branches (map (guarded environment) (toList statements))

-- |
-- A guarded branch: what it gives is used once, and the guards may be used
-- more than once, since a guard that fails goes on to the next.
guarded :: Environment -> Statements.Statements Position -> Uses
guarded environment Statements.Statements {body, done} = once (many guards) (uses inside done)
  where
    (inside, guards) = inOrder environment (toList body)

-- |
-- Statements in order, with what is known after them.
inOrder :: Environment -> [Statement.Statement Position] -> (Environment, Uses)
inOrder environment = \case
  [] -> (environment, Map.empty)
  statement : rest -> case statement of
    Statement.Run {expression} -> go environment (uses environment expression)
    Statement.Bind {patternx, expression} -> go (bind False patternx environment) (uses environment expression)
    Statement.Let {declarations} -> uncurry go (local environment declarations)
    where
      go environment' used = case inOrder environment' rest of
        (after, used') -> (after, once used used')

-- |
-- Statements each of which may be run more than once, as in a do block.
repeated :: Environment -> Statements.Statements Position -> Uses
repeated environment Statements.Statements {body, done} = many (once used (uses inside done))
  where
    (inside, used) = inOrder environment (toList body)

alternative :: Environment -> Bool -> Alternative.Alternative Position -> Uses
alternative environment linear Alternative.Alternative {parameter, rightHandSide} =
  close environment inside (rightSide inside rightHandSide)
  where
    inside = bind linear parameter environment

-- |
-- The uses in an expression whose result is used once.
uses :: Environment -> Expression.Expression Position -> Uses
uses environment = \case
  Expression.Variable {variable} -> name variable
  Expression.Constructor {} -> Map.empty
  Expression.Integer {} -> Map.empty
  Expression.Float {} -> Map.empty
  Expression.Character {} -> Map.empty
  Expression.String {} -> Map.empty
  Expression.Tupling {} -> Map.empty
  Expression.Unit {} -> Map.empty
  Expression.Cons {} -> Map.empty
  Expression.Tuple {elements} -> onces (map go (toList elements))
  Expression.List {items} -> onces (map go (toList items))
  Expression.SequenceFrom {from} -> many (go from)
  Expression.SequenceFromThen {from, thenx} -> many (once (go from) (go thenx))
  Expression.SequenceFromTo {from, to} -> many (once (go from) (go to))
  Expression.SequenceFromThenTo {from, thenx, to} -> many (onces [go from, go thenx, go to])
  Expression.Comprehension {statements} -> repeated environment statements
  Expression.Record {fields} -> onces (map fieldUses (toList fields))
  Expression.Update {base, updates} -> many (onces (go base : map fieldUses (toList updates)))
  call@Expression.Call {} -> spine call []
  Expression.Let {declarations, body} -> case local environment declarations of
    (inside, declared) -> once declared (uses inside body)
  Expression.If {condition, thenx, elsex} -> once (go condition) (branches [go thenx, go elsex])
  Expression.MultiwayIf {branches = bodies} -> branches (map (bodyUses environment) (toList bodies))
  Expression.Case {scrutinee, cases} ->
    let consumed = go scrutinee
        linear = not (Map.null consumed)
     in once consumed (branches (map (alternative environment linear) (toList cases)))
  Expression.Do {statements} -> repeated environment statements
  Expression.Lambda {parameters, body} ->
    many (uses (foldr (bind False) environment (toList parameters)) body)
  Expression.LambdaCase {cases} -> many (onces (map (alternative environment False) (toList cases)))
  Expression.Infix {left, operator, right} -> chain [left] [Just operator] right
  Expression.InfixCons {head, tail} -> chain [head] [Nothing] tail
  Expression.Negate {negative} -> many (infixed negative)
  Expression.Wrap {wrapped} -> go wrapped
  Expression.LeftSection {leftSection, operator} -> calling (operatorHead operator) [Just (infixed leftSection)]
  Expression.LeftSectionCons {leftSection} -> infixed leftSection
  Expression.RightSection {operator, rightSection} -> calling (operatorHead operator) [Nothing, Just (infixed rightSection)]
  Expression.RightSectionCons {rightSection} -> infixed rightSection
  Expression.Annotation {expression} -> go expression
  where
    go = uses environment
    infixed = go . ExpressionInfix.toExpression
    name (position :@ (Local :- variable))
      | Map.member variable (linears environment) = Map.singleton variable (Use position False)
    name _ = Map.empty
    fieldUses = \case
      Expression.Field {field} -> go field
      Expression.Pun {index} -> name index
    -- A call, by its head and what it is given.
    spine callee arguments = case callee of
      Expression.Call {function, argument} -> spine function (argument : arguments)
      _ -> calling (expressionHead callee) (map (Just . go) arguments)
    expressionHead = \case
      Expression.Constructor {} -> Constructing
      Expression.Tupling {} -> Constructing
      Expression.Cons {} -> Constructing
      Expression.Variable {variable = variable@(_ :@ (Local :- function))}
        | Just said <- Map.lookup function (signatures environment) -> Calling (name variable) said
      function -> Calling (go function) []
    operatorHead (position :@ operator) = case operator of
      QualifiedConstructor _ -> Constructing
      QualifiedVariable variable -> expressionHead (Expression.Variable {variable = position :@ variable})
    -- What a head is given, each argument used once or as its parameter
    -- says, with a section's missing argument as nothing.
    calling callee arguments = case callee of
      Constructing -> onces [used | Just used <- arguments]
      Calling used said ->
        onces
          ( used
              : [ if linear then argument else many argument
                | (Just argument, linear) <- zip arguments (map linearly said ++ repeat False)
                ]
          )
    linearly (Parameter linear _) = linear
    -- Operands joined by operators, whose fixities are not known here. Two
    -- operands are what their operator is given; more are used once only
    -- if every operator between them is a constructor.
    chain operands operators = \case
      ExpressionInfix.Expression expression -> joined (reverse (expression : operands)) (reverse operators)
      ExpressionInfix.Infix {left, operator, right} -> chain (left : operands) (Just operator : operators) right
      ExpressionInfix.InfixCons {head, tail} -> chain (head : operands) (Nothing : operators) tail
      ExpressionInfix.Negate {negative} ->
        once (joined (reverse operands) (reverse operators)) (many (infixed negative))
    joined operands operators = case (operands, operators) of
      ([left, right], [operator]) -> calling (maybe Constructing operatorHead operator) [Just (go left), Just (go right)]
      _
        | all constructing operators -> onces (map go operands)
        | otherwise -> many (onces (map go operands))
    constructing = \case
      Nothing -> True
      Just (_ :@ QualifiedConstructor _) -> True
      Just _ -> False

-- |
-- The head of a call: a constructor, which uses each thing it is given
-- once, or anything else, with its own uses and what its signature says of
-- its parameters.
data Head
  = Constructing
  | Calling Uses [Parameter]
