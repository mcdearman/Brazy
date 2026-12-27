{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Expressions, with names resolved. No operators are left to arrange: a
-- call of a variable, constructor, selector or method is a 'CallHead' with
-- its arguments, and any other call is a 'Call'. Checking fills in what it
-- found, such as the evidence a number literal is used with, and makes a
-- few nodes the resolver does not, such as 'Generalized'.
module Semantic.Tree.Expression where

import Core.Representation (Representation)
import qualified Core.Tree.Evidence as Simple (Evidence)
import qualified Core.Tree.Forall as Simple (Forall)
import qualified Core.Tree.Instanciation as Simple (Instanciation (..))
import qualified Core.Tree.Type as Simple (Type)
import qualified Core.Tree.TypeLambda as Simple (Map (..), TypeLambdaOver (..), map)
import Data.Functor.Const (Const)
import qualified Data.Strict.Vector1 as Strict (Vector1)
import qualified Data.Strict.Vector2 as Strict (Vector2)
import qualified Data.Vector.Strict as Strict (Vector)
import Semantic.Connect (Connect (..))
import Semantic.FreeVariables (FreeTermVariables (..))
import qualified Semantic.FreeVariables as FreeVariables
import qualified Semantic.Index.Constructor as Constructor (Index (..))
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope as Null (Environment (..))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check, Resolve)
import Semantic.Tree.Alternative (Alternative (..))
import Semantic.Tree.Body (Body)
import Semantic.Tree.CallHead (CallHead)
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import {-# SOURCE #-} qualified Semantic.Tree.Declarations as Declarations
import Semantic.Tree.Info.Constructor (ConstructorInfo)
import Semantic.Tree.Info.Update (UpdateInfo)
import Semantic.Tree.Lambda (Lambda (..))
import Semantic.Tree.Pattern (Pattern)
import Semantic.Tree.Scheme (Scheme)
import Semantic.Tree.Statements (Statements)
import qualified Semantic.Tree.Statements as Statements (Comprehension, Do)
import Syntax.Position (Position)
import Syntax.StringLiteral (StringLiteral)
import Prelude hiding (Bool (False, True), Either (Left, Right))
import qualified Prelude

data Expression layout stage scope
  = CallHead
      { callHead :: !(CallHead Strict.Vector layout stage scope)
      }
  | -- | A number. An unboxed one, @1#@, is an @Int#@, and its evidence is
    -- of the @Int@ it is.
    Integer
      { startPosition :: !Position,
        integer :: !Integer,
        unboxed :: !Prelude.Bool,
        evidence :: !(Inferred Simple.Evidence stage scope)
      }
  | -- | A number with a point. An unboxed one, @1.0##@, is a @Double#@,
    -- and its evidence is of the @Double@ it is.
    Float
      { startPosition :: !Position,
        float :: !Rational,
        unboxed :: !Prelude.Bool,
        evidence :: !(Inferred Simple.Evidence stage scope)
      }
  | Character
      { startPosition :: !Position,
        character :: !Char
      }
  | String
      { startPosition :: !Position,
        string :: !StringLiteral
      }
  | Tuple
      { startPosition :: !Position,
        elements :: !(Strict.Vector2 (Expression layout stage scope))
      }
  | List
      { startPosition :: !Position,
        items :: !(Strict.Vector (Expression layout stage scope))
      }
  | Comprehension
      { startPosition :: !Position,
        statements :: !(Statements Statements.Comprehension layout stage scope)
      }
  | Record
      { constructorPosition :: !Position,
        constructor :: !(Constructor.Index scope),
        constructorInfo :: !(Inferred ConstructorInfo stage scope),
        fields :: !(Strict.Vector (Field layout stage scope))
      }
  | Update
      { base :: !(Expression layout stage scope),
        updatePosition :: !Position,
        updateType :: !(Type2.Index scope),
        updates :: !(Strict.Vector1 (Field layout stage scope)),
        updateInfo :: !(Inferred UpdateInfo stage scope),
        permissive :: !Prelude.Bool
      }
  | Call
      { function :: !(Expression layout stage scope),
        argument :: !(Expression layout stage scope)
      }
  | Let
      { declarations :: !(Declarations.Local layout stage scope),
        letBody :: !(Expression layout stage (Scope.Declaration ':+ scope))
      }
  | If
      { condition :: !(Expression layout stage scope),
        thenx :: !(Expression layout stage scope),
        elsex :: !(Expression layout stage scope)
      }
  | MultiwayIf
      { branches :: !(Strict.Vector1 (Body layout stage scope))
      }
  | Case
      { startPosition :: !Position,
        scrutinee :: !(Expression layout stage scope),
        cases :: !(Strict.Vector (Alternative layout stage scope))
      }
  | Do
      { startPosition :: !Position,
        dox :: !(Statements Statements.Do layout stage scope)
      }
  | Lambda
      { startPosition :: !Position,
        -- | The levity at which the function is given its argument, as its
        -- type says: strict for @!a -> b@ (see "Semantic.Check.Arrow").
        levity :: !(Inferred Simple.Type stage scope),
        parameter :: !(Pattern Position stage scope),
        body :: !(Lambda layout stage (Scope.Pattern ':+ scope))
      }
  | LambdaCase
      { startPosition :: !Position,
        -- | The levity at which the function is given its argument, as for
        -- 'Lambda'.
        levity :: !(Inferred Simple.Type stage scope),
        cases :: !(Strict.Vector (Alternative layout stage scope))
      }
  | RightSection
      { operatorPosition :: !Position,
        left :: !(CallHead (Const ()) layout stage scope),
        right :: !(Expression layout stage scope)
      }
  | -- | A left section with postfix operators off: a function of the
    -- operator's second argument, @\y -> operator operand y@.
    LeftSection
      { operatorPosition :: !Position,
        operator :: !(CallHead (Const ()) layout stage scope),
        operand :: !(Expression layout stage scope)
      }
  | Annotation
      { expression :: !(Explicit layout stage scope),
        operatorPosition :: !Position,
        annotation :: !(Scheme Position stage scope),
        instanciation :: !(Inferred Simple.Instanciation stage scope)
      }
  | -- | An expression of a type with a @forall@ of its own, for a
    -- constructor to hold. The checker makes these, where it finds an
    -- expression in the place of something a constructor holds this way.
    Generalized
      { expression :: !(Explicit layout stage scope)
      }
  | -- | Something whose scheme names parameters, given them all at once,
    -- as the arguments it is written with first. The checker makes these.
    Saturated
      { saturated :: !(Expression layout stage scope),
        saturatedArguments :: !(Strict.Vector (Expression layout stage scope))
      }
  | -- | A lambda that takes so many of its parameters all at once, as the
    -- parameters a scheme names are given. The checker makes these.
    Uncurried
      { uncurriedCount :: !Prelude.Int,
        uncurried :: !(Expression layout stage scope)
      }
  | -- | What a function is given that it is given evaluated, as a function
    -- of type @!a -> b@ is. The checker makes these.
    Evaluated
      { -- | How it is kept.
        representation :: !Representation,
        evaluated :: !(Expression layout stage scope)
      }
  | -- | What a function is given at a levity that is a variable, as a
    -- class's default gives a function of type @~!s a -> b@ with @s@ the
    -- class's variable: it is evaluated first if the levity turns out to be
    -- strict once the default is put in an instance. The scheme is that of
    -- the parameter. The checker makes these.
    EvaluatedAt
      { scheme :: !(Simple.Forall scope),
        evaluated :: !(Expression layout stage scope)
      }
  | -- | What an anonymous newtype holds, made into one, @newtype e@. The
    -- checker leaves what is inside, so only the resolver makes these.
    Wrap
      { startPosition :: !Position,
        wrapped :: !(Expression layout stage scope)
      }
  | RunST
      { startPosition :: !Position,
        imperative :: !(Expression layout stage scope)
      }
  | -- | @runST@ with no action after it. It is not a function that can be
    -- given anything, so this is only allowed where the checker can see
    -- what it is given all the same, and nothing of it is left once a
    -- program is checked.
    RunSTAlone
      { startPosition :: !Position
      }
  | Negate
      { startPosition :: !Position,
        evidence :: !(Inferred Simple.Evidence stage scope),
        negative :: !(Expression layout stage scope)
      }
  deriving (Show)

instance Scope.Show (Expression layout stage) where
  showsPrec = showsPrec

instance Shift0.Functor (Expression layout stage) where
  map = Shift.mapDefault

instance Shift.Functor (Expression layout stage) where
  map category = \case
    CallHead {callHead} -> CallHead {callHead = Shift.map category callHead}
    Integer {startPosition, integer, unboxed, evidence} ->
      Integer
        { startPosition,
          integer,
          unboxed,
          evidence = Shift.map category evidence
        }
    Float {startPosition, float, unboxed, evidence} ->
      Float
        { startPosition,
          float,
          unboxed,
          evidence = Shift.map category evidence
        }
    Character {startPosition, character} -> Character {startPosition, character}
    String {startPosition, string} -> String {startPosition, string}
    Tuple {startPosition, elements} ->
      Tuple
        { startPosition,
          elements = fmap (Shift.map category) elements
        }
    List {startPosition, items} ->
      List
        { startPosition,
          items = fmap (Shift.map category) items
        }
    Comprehension {startPosition, statements} ->
      Comprehension
        { startPosition,
          statements = Shift.map category statements
        }
    Record {constructorPosition, constructor, constructorInfo, fields} ->
      Record
        { constructorPosition,
          constructor = Shift.map category constructor,
          constructorInfo = Shift.map category constructorInfo,
          fields = fmap (Shift.map category) fields
        }
    Update {base, updatePosition, updateType, updates, updateInfo, permissive} ->
      Update
        { base = Shift.map category base,
          updatePosition,
          updateType = Shift.map category updateType,
          updates = fmap (Shift.map category) updates,
          updateInfo = Shift.map category updateInfo,
          permissive
        }
    Call {function, argument} ->
      Call
        { function = Shift.map category function,
          argument = Shift.map category argument
        }
    Let {declarations, letBody} ->
      Let
        { declarations = Shift.map category declarations,
          letBody = Shift.map (Shift.Over category) letBody
        }
    If {condition, thenx, elsex} ->
      If
        { condition = Shift.map category condition,
          thenx = Shift.map category thenx,
          elsex = Shift.map category elsex
        }
    MultiwayIf {branches} ->
      MultiwayIf
        { branches = fmap (Shift.map category) branches
        }
    Case {startPosition, scrutinee, cases} ->
      Case
        { startPosition,
          scrutinee = Shift.map category scrutinee,
          cases = fmap (Shift.map category) cases
        }
    Do {startPosition, dox} ->
      Do
        { startPosition,
          dox = Shift.map category dox
        }
    Lambda {startPosition, levity, parameter, body} ->
      Lambda
        { startPosition,
          levity = Shift.map category levity,
          parameter = Shift.map category parameter,
          body = Shift.map (Shift.Over category) body
        }
    LambdaCase {startPosition, levity, cases} ->
      LambdaCase
        { startPosition,
          levity = Shift.map category levity,
          cases = fmap (Shift.map category) cases
        }
    RightSection {operatorPosition, left, right} ->
      RightSection
        { operatorPosition,
          left = Shift.map category left,
          right = Shift.map category right
        }
    LeftSection {operatorPosition, operator, operand} ->
      LeftSection
        { operatorPosition,
          operator = Shift.map category operator,
          operand = Shift.map category operand
        }
    Generalized {expression} -> Generalized {expression = Shift.map category expression}
    Saturated {saturated, saturatedArguments} ->
      Saturated {saturated = Shift.map category saturated, saturatedArguments = Shift.map category <$> saturatedArguments}
    Uncurried {uncurriedCount, uncurried} -> Uncurried {uncurriedCount, uncurried = Shift.map category uncurried}
    Evaluated {representation, evaluated} -> Evaluated {representation, evaluated = Shift.map category evaluated}
    EvaluatedAt {scheme, evaluated} -> EvaluatedAt {scheme = Shift.map category scheme, evaluated = Shift.map category evaluated}
    RunSTAlone {startPosition} -> RunSTAlone {startPosition}
    Annotation {expression, operatorPosition, annotation, instanciation} ->
      Annotation
        { expression = Shift.map category expression,
          operatorPosition,
          annotation = Shift.map category annotation,
          instanciation = Shift.map category instanciation
        }
    RunST {startPosition, imperative} ->
      RunST
        { startPosition,
          imperative = Shift.map category imperative
        }
    Wrap {startPosition, wrapped} -> Wrap {startPosition, wrapped = Shift.map category wrapped}
    Negate {startPosition, evidence, negative} ->
      Negate
        { startPosition,
          evidence = Shift.map category evidence,
          negative = Shift.map category negative
        }

instance FreeTermVariables Expression where
  freeTermVariables target = \case
    CallHead {callHead} -> freeTermVariables target callHead
    Integer {} -> []
    Float {} -> []
    Character {} -> []
    String {} -> []
    Tuple {elements} -> foldMap (freeTermVariables target) elements
    List {items} -> foldMap (freeTermVariables target) items
    Comprehension {statements} -> freeTermVariables target statements
    Record {fields} -> foldMap (freeTermVariables target) fields
    Update {base, updates} ->
      freeTermVariables target base ++ foldMap (freeTermVariables target) updates
    Call {function, argument} -> freeTermVariables target function ++ freeTermVariables target argument
    Let {declarations, letBody} ->
      concat
        [ freeTermVariables target declarations,
          freeTermVariables (FreeVariables.Over target) letBody
        ]
    If {condition, thenx, elsex} ->
      concat
        [ freeTermVariables target condition,
          freeTermVariables target thenx,
          freeTermVariables target elsex
        ]
    MultiwayIf {branches} -> foldMap (freeTermVariables target) branches
    Case {scrutinee, cases} ->
      concat
        [ freeTermVariables target scrutinee,
          foldMap (freeTermVariables target) cases
        ]
    Do {dox} -> freeTermVariables target dox
    Lambda {body} ->
      freeTermVariables (FreeVariables.Over target) body
    LambdaCase {cases} -> foldMap (freeTermVariables target) cases
    RightSection {left, right} ->
      concat
        [ freeTermVariables target left,
          freeTermVariables target right
        ]
    LeftSection {operator, operand} ->
      concat
        [ freeTermVariables target operator,
          freeTermVariables target operand
        ]
    Annotation {expression} ->
      freeTermVariables target expression
    Generalized {expression} ->
      freeTermVariables target expression
    Saturated {saturated, saturatedArguments} ->
      freeTermVariables target saturated ++ foldMap (freeTermVariables target) saturatedArguments
    Uncurried {uncurried} -> freeTermVariables target uncurried
    Evaluated {evaluated} -> freeTermVariables target evaluated
    EvaluatedAt {evaluated} -> freeTermVariables target evaluated
    RunSTAlone {} -> []
    RunST {imperative} -> freeTermVariables target imperative
    Wrap {wrapped} -> freeTermVariables target wrapped
    Negate {negative} -> freeTermVariables target negative

instance Connect Expression where
  connect = \case
    CallHead {callHead} -> CallHead {callHead = connect callHead}
    Integer {startPosition, integer, unboxed} ->
      Integer
        { startPosition,
          integer,
          unboxed,
          evidence = Inferred
        }
    Float {startPosition, float, unboxed} ->
      Float
        { startPosition,
          float,
          unboxed,
          evidence = Inferred
        }
    Character {startPosition, character} ->
      Character
        { startPosition,
          character
        }
    String {startPosition, string} ->
      String
        { startPosition,
          string
        }
    Tuple {startPosition, elements} ->
      Tuple
        { startPosition,
          elements = connect <$> elements
        }
    List {startPosition, items} ->
      List
        { startPosition,
          items = connect <$> items
        }
    Comprehension {startPosition, statements} ->
      Comprehension
        { startPosition,
          statements = connect statements
        }
    Record {constructorPosition, constructor, fields} ->
      Record
        { constructorPosition,
          constructor,
          constructorInfo = Inferred,
          fields = connect <$> fields
        }
    Update {base, updatePosition, updateType, updates, permissive} ->
      Update
        { base = connect base,
          updatePosition,
          updateType,
          updates = connect <$> updates,
          updateInfo = Inferred,
          permissive
        }
    Call {function, argument} ->
      Call
        { function = connect function,
          argument = connect argument
        }
    Let {declarations, letBody} ->
      Let
        { declarations = connect declarations,
          letBody = connect letBody
        }
    If {condition, thenx, elsex} ->
      If
        { condition = connect condition,
          thenx = connect thenx,
          elsex = connect elsex
        }
    MultiwayIf {branches} ->
      MultiwayIf
        { branches = connect <$> branches
        }
    Case {startPosition, scrutinee, cases} ->
      Case
        { startPosition,
          scrutinee = connect scrutinee,
          cases = connect <$> cases
        }
    Do {startPosition, dox} ->
      Do
        { startPosition,
          dox = connect dox
        }
    Lambda {startPosition, levity, parameter, body} ->
      Lambda
        { startPosition,
          levity,
          parameter,
          body = connect body
        }
    LambdaCase {startPosition, levity, cases} ->
      LambdaCase
        { startPosition,
          levity,
          cases = connect <$> cases
        }
    RightSection {operatorPosition, left, right} ->
      RightSection
        { operatorPosition,
          left = connect left,
          right = connect right
        }
    LeftSection {operatorPosition, operator, operand} ->
      LeftSection
        { operatorPosition,
          operator = connect operator,
          operand = connect operand
        }
    Generalized {expression} -> Generalized {expression = connect expression}
    Saturated {saturated, saturatedArguments} ->
      Saturated {saturated = connect saturated, saturatedArguments = connect <$> saturatedArguments}
    Uncurried {uncurriedCount, uncurried} -> Uncurried {uncurriedCount, uncurried = connect uncurried}
    Evaluated {representation, evaluated} -> Evaluated {representation, evaluated = connect evaluated}
    EvaluatedAt {scheme, evaluated} -> EvaluatedAt {scheme, evaluated = connect evaluated}
    RunSTAlone {startPosition} -> RunSTAlone {startPosition}
    Annotation {expression, operatorPosition, annotation} ->
      Annotation
        { expression = connect expression,
          operatorPosition,
          annotation,
          instanciation = Inferred
        }
    RunST {startPosition, imperative} ->
      RunST
        { startPosition,
          imperative = connect imperative
        }
    Wrap {startPosition, wrapped} -> Wrap {startPosition, wrapped = connect wrapped}
    Negate {startPosition, negative} ->
      Negate
        { startPosition,
          evidence = Inferred,
          negative = connect negative
        }
  seperate = \case
    CallHead {callHead} -> CallHead {callHead = seperate callHead}
    Integer {startPosition, integer, unboxed, evidence} -> Integer {startPosition, integer, unboxed, evidence}
    Float {startPosition, float, unboxed, evidence} -> Float {startPosition, float, unboxed, evidence}
    Character {startPosition, character} -> Character {startPosition, character}
    String {startPosition, string} -> String {startPosition, string}
    Tuple {startPosition, elements} ->
      Tuple
        { startPosition,
          elements = seperate <$> elements
        }
    List {startPosition, items} ->
      List
        { startPosition,
          items = seperate <$> items
        }
    Comprehension {startPosition, statements} ->
      Comprehension
        { startPosition,
          statements = seperate statements
        }
    Record {constructorPosition, constructor, constructorInfo, fields} ->
      Record
        { constructorPosition,
          constructor,
          constructorInfo,
          fields = seperate <$> fields
        }
    Update {base, updatePosition, updateType, updates, updateInfo, permissive} ->
      Update
        { base = seperate base,
          updatePosition,
          updateType,
          updates = seperate <$> updates,
          updateInfo,
          permissive
        }
    Call {function, argument} ->
      Call
        { function = seperate function,
          argument = seperate argument
        }
    Let {declarations, letBody} ->
      Let
        { declarations = seperate declarations,
          letBody = seperate letBody
        }
    If {condition, thenx, elsex} ->
      If
        { condition = seperate condition,
          thenx = seperate thenx,
          elsex = seperate elsex
        }
    MultiwayIf {branches} ->
      MultiwayIf
        { branches = seperate <$> branches
        }
    Case {startPosition, scrutinee, cases} ->
      Case
        { startPosition,
          scrutinee = seperate scrutinee,
          cases = seperate <$> cases
        }
    Do {startPosition, dox} ->
      Do
        { startPosition,
          dox = seperate dox
        }
    Lambda {startPosition, levity, parameter, body} ->
      Lambda
        { startPosition,
          levity,
          parameter,
          body = seperate body
        }
    LambdaCase {startPosition, levity, cases} ->
      LambdaCase
        { startPosition,
          levity,
          cases = seperate <$> cases
        }
    RightSection {operatorPosition, left, right} ->
      RightSection
        { operatorPosition,
          left = seperate left,
          right = seperate right
        }
    LeftSection {operatorPosition, operator, operand} ->
      LeftSection
        { operatorPosition,
          operator = seperate operator,
          operand = seperate operand
        }
    Generalized {expression} -> Generalized {expression = seperate expression}
    Saturated {saturated, saturatedArguments} ->
      Saturated {saturated = seperate saturated, saturatedArguments = seperate <$> saturatedArguments}
    Uncurried {uncurriedCount, uncurried} -> Uncurried {uncurriedCount, uncurried = seperate uncurried}
    Evaluated {representation, evaluated} -> Evaluated {representation, evaluated = seperate evaluated}
    EvaluatedAt {scheme, evaluated} -> EvaluatedAt {scheme, evaluated = seperate evaluated}
    RunSTAlone {startPosition} -> RunSTAlone {startPosition}
    RunST {startPosition, imperative} ->
      RunST
        { startPosition,
          imperative = seperate imperative
        }
    Wrap {startPosition, wrapped} -> Wrap {startPosition, wrapped = seperate wrapped}
    Annotation {expression, operatorPosition, annotation, instanciation} ->
      Annotation
        { expression = seperate expression,
          operatorPosition,
          annotation,
          instanciation
        }
    Negate {startPosition, evidence, negative} ->
      Negate
        { startPosition,
          evidence,
          negative = seperate negative
        }

data Field layout stage scope
  = Field
  { index :: !Int,
    field :: !(Expression layout stage scope)
  }
  deriving (Show)

instance Shift0.Functor (Field layout stage) where
  map = Shift.mapDefault

instance Shift.Functor (Field layout stage) where
  map category Field {index, field} =
    Field
      { index,
        field = Shift.map category field
      }

instance FreeTermVariables Field where
  freeTermVariables target Field {field} = freeTermVariables target field

instance Connect Field where
  connect Field {index, field} =
    Field
      { index,
        field = connect field
      }
  seperate Field {index, field} =
    Field
      { index,
        field = seperate field
      }

data Explicit layout stage scope where
  Explicit :: !(Expression layout Resolve (Scope.Local ':+ scope)) -> Explicit layout Resolve scope
  Known :: !(Simple.TypeLambdaOver (Expression layout Check) scope) -> Explicit layout Check scope

instance Show (Explicit layout stage scope) where
  showsPrec d = \case
    Explicit expression -> showParen (d > 10) $ showString "Explicit " . showsPrec 11 expression
    Known expression -> showParen (d > 10) $ showString "Known " . showsPrec 11 expression

instance Shift0.Functor (Explicit layout stage) where
  map = Shift.mapDefault

instance Shift.Functor (Explicit layout stage) where
  map category = \case
    Explicit expression -> Explicit (Shift.map (Shift.Over category) expression)
    Known expression -> Known (Shift.map category expression)

instance FreeTermVariables Explicit where
  freeTermVariables target (Explicit expression) = freeTermVariables (FreeVariables.Over target) expression

instance Connect Explicit where
  connect (Explicit expression) = Explicit (connect expression)
  seperate (Known expression) = Known (Simple.map (Simple.Map seperate) expression)
