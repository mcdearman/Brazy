{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Resolves an expression. Names become indexes; a variable or constructor
-- applied to arguments becomes one call with all of them; arithmetic
-- sequences become calls of the @enumFrom@ methods; record fields are
-- matched to the constructor's own entries; and infix expressions and
-- sections are handed to "Semantic.Resolve.Temporary.ExpressionInfix" to
-- be grouped by fixity.
module Semantic.Resolve.Go.Expression where

import Data.Foldable (toList)
import Data.Functor.Const (Const (..))
import qualified Data.Map as Map
import qualified Data.Strict.Maybe as Strict
import qualified Data.Vector.Strict as Strict.Vector
import Error (mismatchSelectors, unneededFieldQualification)
import qualified Semantic.Index.Constructor as Constructor (Index (..), cons, tuple)
import qualified Semantic.Index.Method as Method
import qualified Semantic.Index.Selector as Selector
import qualified Semantic.Index.Term2 as Term2
import Semantic.Layout (Normal)
import qualified Semantic.Resolve.Binding.Constructor as Constructor (Detail (..), get)
import qualified Semantic.Resolve.Binding.Term as Term (Detail (..), get)
import Semantic.Resolve.Context
  ( Context (..),
    (!-),
    (!-%),
    (!-*),
    (!=),
    (!=*~),
    (!=~),
  )
import qualified Semantic.Resolve.Go.Alternative as Alternative (resolve)
import qualified Semantic.Resolve.Go.Body as Body
import qualified Semantic.Resolve.Go.CallHead as CallHead
import {-# SOURCE #-} qualified Semantic.Resolve.Go.Declarations as Declarations
import qualified Semantic.Resolve.Go.Lambda as Lambda (resolve)
import qualified Semantic.Resolve.Go.Pattern as Pattern (augment, resolve)
import qualified Semantic.Resolve.Go.Scheme as Scheme (augment, resolve)
import qualified Semantic.Resolve.Go.Statements as Statements (resolve)
import {-# SOURCE #-} qualified Semantic.Resolve.Temporary.ExpressionInfix as Infix (fix, fixWith, resolve)
import Semantic.Stage (Resolve)
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import Semantic.Tree.Expression (Explicit (..), Expression (..), Field (..))
import Syntax.Extensions (permissiveUpdates, postfixOperators)
import Syntax.Position (Position)
import qualified Syntax.Tree.Expression as Syntax (Expression (..), Field (..))
import qualified Syntax.Tree.ExpressionInfix as Syntax.Infix
import Syntax.Tree.Fixity (Associativity (..), Fixity (..))
import Syntax.Tree.Marked (Marked (..))
import Syntax.Variable (QualifiedName (..), QualifiedVariable (..), Qualifiers (..))
import Prelude hiding (Bool (False, True), Either (Left, Right))

resolveTerm2 ::
  Position ->
  Term2.Index scope ->
  [Expression Normal Resolve scope] ->
  Expression Normal Resolve scope
resolveTerm2 startPosition Term2.RunST [] = RunSTAlone {startPosition}
resolveTerm2 startPosition Term2.RunST (imperative : rest) =
  foldl
    (\function argument -> Call {function, argument})
    RunST
      { startPosition,
        imperative
      }
    rest
resolveTerm2 position index arguments =
  CallHead
    { callHead = CallHead.resolveVariable position index $ Strict.Vector.fromList arguments
    }

resolveConstructor2 ::
  Position ->
  Constructor.Index scope ->
  [Expression Normal Resolve scope] ->
  Expression Normal Resolve scope
resolveConstructor2 position constructor arguments =
  CallHead
    { callHead = CallHead.resolveConstructor position constructor $ Strict.Vector.fromList arguments
    }

resolve :: Context scope -> Syntax.Expression Position -> Expression Normal Resolve scope
resolve context expression = resolveWith context expression []

resolveWith ::
  Context scope ->
  Syntax.Expression Position ->
  [Expression Normal Resolve scope] ->
  Expression Normal Resolve scope
resolveWith context Syntax.Variable {variable = startPosition :@ variable} arguments =
  resolveTerm2 startPosition (context !-* startPosition :@ variable) arguments
resolveWith context Syntax.Constructor {constructor = startPosition :@ constructor} arguments =
  resolveConstructor2 startPosition (context !=*~ startPosition :@ constructor) arguments
resolveWith _ Syntax.Unit {startPosition} arguments =
  resolveConstructor2 startPosition (Constructor.tuple 0) arguments
resolveWith _ Syntax.Tupling {startPosition, count} arguments =
  resolveConstructor2 startPosition (Constructor.tuple $ count + 1) arguments
resolveWith _ Syntax.Cons {startPosition} arguments =
  resolveConstructor2 startPosition Constructor.cons arguments
resolveWith context Syntax.Call {function, argument} arguments =
  resolveWith context function (resolve context argument : arguments)
resolveWith context expression arguments@(_ : _) =
  foldl call (resolve context expression) arguments
  where
    call function argument =
      Call
        { function,
          argument
        }
resolveWith context expression [] = case expression of
  Syntax.Integer {startPosition, integer, unboxed} ->
    Integer
      { startPosition,
        integer,
        unboxed,
        evidence = Inferred
      }
  Syntax.Float {startPosition, float, unboxed} ->
    Float
      { startPosition,
        float,
        unboxed,
        evidence = Inferred
      }
  Syntax.Character {startPosition, character} -> Character {startPosition, character}
  Syntax.Wrap {startPosition, wrapped} -> Wrap {startPosition, wrapped = resolve context wrapped}
  Syntax.String {startPosition, string} -> String {startPosition, string}
  Syntax.Tuple {startPosition, elements} ->
    Tuple
      { startPosition,
        elements = fmap (resolve context) elements
      }
  Syntax.List {startPosition, items} ->
    List
      { startPosition,
        items = fmap (resolve context) items
      }
  Syntax.SequenceFrom {startPosition, from} ->
    let arguments = [resolve context from]
     in resolveTerm2 startPosition (Term2.Method Method.enumFrom) arguments
  Syntax.SequenceFromThen {startPosition, from, thenx} ->
    let arguments = [resolve context from, resolve context thenx]
     in resolveTerm2 startPosition (Term2.Method Method.enumFromThen) arguments
  Syntax.SequenceFromTo {startPosition, from, to} ->
    let arguments = [resolve context from, resolve context to]
     in resolveTerm2 startPosition (Term2.Method Method.enumFromTo) arguments
  Syntax.SequenceFromThenTo {startPosition, from, thenx, to} ->
    let arguments = [resolve context from, resolve context thenx, resolve context to]
     in resolveTerm2 startPosition (Term2.Method Method.enumFromThenTo) arguments
  Syntax.Comprehension {startPosition, statements} ->
    Comprehension
      { startPosition,
        statements = Statements.resolve context statements
      }
  Syntax.Record {startPosition, constructor, fields} ->
    case Constructor.get $ context != constructor of
      Constructor.Binding
        { index = Constructor.Index {typeIndex = typex, constructorIndex},
          fields = indexes,
          selections,
          fielded
        } ->
          Record
            { constructorPosition = startPosition,
              constructor = Constructor.Index {typeIndex = typex, constructorIndex},
              constructorInfo = Inferred,
              fields = fmap resolveField fields
            }
          where
            resolveField = \case
              Syntax.Field {index, field} -> make index (resolve context field)
              Syntax.Pun {index = variable@(position :@ _ :- localName)} ->
                let index = context !-* position :@ Local :- localName
                 in make variable $ resolveTerm2 position index []
            make name@(position :@ (path :- root)) field
              | fielded,
                Just index <- Map.lookup root indexes = case path of
                  _ :. _ -> unneededFieldQualification position
                  Local -> Field {index, field}
              | Selector.Index {typeIndex = typex', selectorIndex = selector} <- context !-% name,
                typex == typex',
                Strict.Just redirect <- selections Strict.Vector.! selector =
                  Field {index = redirect, field}
              | otherwise = mismatchSelectors position
  Syntax.Update {base, updatePosition, updates} -> case first of
    Selector.Index {typeIndex = typex} ->
      Update
        { base = resolve context base,
          updatePosition,
          updateType = typex,
          updates = fmap resolveSelect updates,
          updateInfo = Inferred,
          permissive = permissiveUpdates $ extensions context
        }
      where
        resolveSelect = \case
          Syntax.Field {index, field} -> make index (resolve context field)
          Syntax.Pun {index = variable@(position :@ _ :- localName)} ->
            let index = context !-* position :@ Local :- localName
             in make variable $ resolveTerm2 position index []
        make name@(position :@ _) field
          | Selector.Index {typeIndex = typex', selectorIndex = selector} <- context !-% name,
            typex == typex' =
              Field {index = selector, field}
          | otherwise = mismatchSelectors position
    where
      first = case head (toList updates) of
        Syntax.Field {index} -> context !-% index
        Syntax.Pun {index} -> context !-% index
  Syntax.Let {declarations, body}
    | (context, declarations) <- Declarations.resolve context declarations ->
        Let
          { declarations,
            letBody = resolve context body
          }
  Syntax.If {condition, thenx, elsex} ->
    If
      { condition = resolve context condition,
        thenx = resolve context thenx,
        elsex = resolve context elsex
      }
  Syntax.MultiwayIf {branches} ->
    MultiwayIf
      { branches = fmap (Body.resolve context) branches
      }
  Syntax.Case {startPosition, scrutinee, cases} ->
    Case
      { startPosition,
        scrutinee = resolve context scrutinee,
        cases = fmap (Alternative.resolve context) cases
      }
  Syntax.Do {startPosition, statements} ->
    Do
      { startPosition,
        dox = Statements.resolve context statements
      }
  Syntax.Lambda {startPosition, parameters, body}
    | parameters <- toList parameters,
      initial <- head parameters,
      patterns <- tail parameters,
      parameter <- Pattern.resolve context initial ->
        Lambda
          { startPosition,
            levity = Inferred,
            parameter,
            body = Lambda.resolve (Pattern.augment parameter context) patterns body
          }
  Syntax.LambdaCase {startPosition, cases} ->
    LambdaCase
      { startPosition,
        levity = Inferred,
        cases = fmap (Alternative.resolve context) cases
      }
  Syntax.Infix {left, operator, right} ->
    Infix.fix $
      Infix.resolve
        context
        Syntax.Infix.Infix
          { left,
            operator,
            right
          }
  Syntax.InfixCons {head, operatorPosition, tail} ->
    Infix.fix $
      Infix.resolve
        context
        Syntax.Infix.InfixCons
          { head,
            operatorPosition,
            tail
          }
  Syntax.Negate {startPosition, negative} ->
    Infix.fix $
      Infix.resolve
        context
        Syntax.Infix.Negate
          { startPosition,
            negative
          }
  Syntax.LeftSection {leftSection, operator = operatorPosition :@ operator}
    | not postfix -> case operator of
        QualifiedVariable operator -> LeftSection {operatorPosition, operator = function, operand}
          where
            Term.Binding {index, fixity} = Term.get $ context !- operatorPosition :@ operator
            function = CallHead.resolveVariable operatorPosition index (Const ())
            operand = section Left fixity leftSection
        QualifiedConstructor name -> LeftSection {operatorPosition, operator = function, operand}
          where
            Constructor.Binding {index, fixity} = Constructor.get $ context !=~ operatorPosition :@ name
            function = CallHead.resolveConstructor operatorPosition index (Const ())
            operand = section Left fixity leftSection
  Syntax.LeftSection {leftSection, operator = operatorPosition :@ operator} -> case operator of
    QualifiedVariable operator -> resolveTerm2 operatorPosition index [left]
      where
        Term.Binding {index, fixity} = Term.get $ context !- operatorPosition :@ operator
        left = section Left fixity leftSection
    QualifiedConstructor operator -> resolveConstructor2 operatorPosition index [left]
      where
        Constructor.Binding {index, fixity} = Constructor.get $ context !=~ operatorPosition :@ operator
        left = section Left fixity leftSection
  Syntax.LeftSectionCons {operatorPosition, leftSection}
    | not postfix ->
        LeftSection
          { operatorPosition,
            operator = CallHead.resolveConstructor operatorPosition Constructor.cons (Const ()),
            operand = section Left fixity leftSection
          }
    where
      fixity = Fixity {associativity = Right, precedence = 5}
  Syntax.LeftSectionCons {operatorPosition, leftSection} ->
    resolveConstructor2 operatorPosition Constructor.cons [left]
    where
      fixity = Fixity {associativity = Right, precedence = 5}
      left = section Left fixity leftSection
  Syntax.RightSection {operator = operatorPosition :@ operator, rightSection} -> case operator of
    QualifiedVariable operator -> RightSection {operatorPosition, left, right}
      where
        Term.Binding {index, fixity} = Term.get $ context !- operatorPosition :@ operator
        left = CallHead.resolveVariable operatorPosition index (Const ())
        right = section Right fixity rightSection
    QualifiedConstructor name -> RightSection {operatorPosition, left, right}
      where
        Constructor.Binding {index, fixity} = Constructor.get $ context !=~ operatorPosition :@ name
        left = CallHead.resolveConstructor operatorPosition index (Const ())
        right = section Right fixity rightSection
  Syntax.RightSectionCons {operatorPosition, rightSection} ->
    RightSection {operatorPosition, left, right}
    where
      left = CallHead.resolveConstructor operatorPosition Constructor.cons (Const ())
      right = section Right fixity rightSection
      fixity = Fixity {associativity = Right, precedence = 5}
  Syntax.Annotation {expression, operatorPosition, annotation} ->
    let scheme' = Scheme.resolve context annotation
        context' = Scheme.augment scheme' context
     in Annotation
          { expression = Explicit $ resolve context' expression,
            operatorPosition,
            annotation = scheme',
            instanciation = Inferred
          }
  where
    postfix = postfixOperators $ extensions context
    section wanted Fixity {associativity, precedence} section
      | wanted == associativity =
          Infix.fixWith (Just associativity) precedence $ Infix.resolve context section
      | otherwise =
          Infix.fixWith Nothing (precedence + 1) $ Infix.resolve context section
