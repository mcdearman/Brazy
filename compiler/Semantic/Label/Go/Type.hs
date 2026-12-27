-- |
-- Turning a resolved type back into a syntax tree: each index is replaced
-- by the name a "Semantic.Label.Context" has for it, and each builtin by
-- its name, unqualified, as a program writes it. Error messages print types
-- this way, so that a type an error shows can be written back in a
-- signature: the operators of regions are written between what they are
-- given, with brackets only where they are needed.
module Semantic.Label.Go.Type where

import Data.Text (pack)
import qualified Data.Vector.Strict as Strict.Vector
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Label.Binding.Type as Label (TypeBinding (..))
import qualified Semantic.Label.Context as Label (Context, (!-.*), (!=.), (!=.*))
import Semantic.Stage (Resolve)
import Semantic.Tree.Type (Synonym (NoSynonym), Type (..))
import Semantic.Tree.Scheme (Scheme (..))
import qualified Semantic.Tree.Constraint as Constraint (Constraint (..))
import qualified Semantic.Tree.Constraints as Semantic (Constraints (..))
import Semantic.Tree.TypePattern (TypePattern (..))
import qualified Semantic.Index.Table.Local as Local.Table (Table (..))
import qualified Semantic.Index.Table.Term as Term.Table (Table (..))
import qualified Semantic.Index.Table.Type as Type.Table (Table (..))
import qualified Semantic.Label.Binding.Local as Label (LocalBinding (..))
import qualified Semantic.Label.Binding.Local as Label.LocalBinding (name)
import qualified Semantic.Label.Context as Label (Context (..))
import qualified Data.Vector as Vector ((!))
import qualified Syntax.Tree.Constraint as Syntax.Constraint (Constraint (..))
import qualified Syntax.Tree.Constraints as Syntax.Constraints (Constraints (..))
import qualified Syntax.Tree.Scheme as Syntax (Scheme)
import qualified Syntax.Tree.Scheme as Syntax.Scheme (Scheme (..))
import qualified Syntax.Tree.TypePattern as Syntax.TypePattern (TypePattern (..))
import Syntax.Lexer (constructorIdentifier, operatorType)
import Syntax.Tree.Marked (Marked (..))
import qualified Syntax.Tree.Type as Syntax (Multiplicity (..), Type (..))
import qualified Data.Strict.Maybe as Strict
import qualified Syntax.Tree.TypeInfix as TypeInfix (Infix (..))
import Syntax.Variable
  ( Constructor (ConstructorIdentifier),
    QualifiedConstructor ((:=)),
    QualifiedConstructorIdentifier (..),
    Qualifiers (..),
  )
import Prelude hiding (Bool (False, True))

label :: Label.Context scope -> Type unit Resolve scope -> Syntax.Type ()
label context = \case
  Variable {variable} ->
    Syntax.Variable
      { startPosition = (),
        variable = () :@ context Label.!-.* variable
      }
  Constructor {constructor} -> case constructor of
    Type2.Index constructor ->
      Syntax.Constructor
        { startPosition = (),
          constructor = () :@ context Label.!=.* constructor
        }
    Type2.Lifted lifted ->
      Constructor.run normal all lifted
      where
        normal typeIndex constructorIndex
          | Label.TypeBinding {constructorNames} <- context Label.!=. typeIndex =
              Syntax.Lifted
                { startPosition = (),
                  lifted = () :@ constructorNames Strict.Vector.! constructorIndex
                }
        all =
          Constructor.All
            { bool,
              list,
              nonEmpty,
              tuplex,
              ordering,
              ratio,
              io,
              sized
            }
        bool Constructor.False = builtin "False"
        bool Constructor.True = builtin "True"
        list Constructor.Nil =
          Syntax.LiftedList
            { startPosition = (),
              items = Strict.Vector.empty
            }
        list Constructor.Cons =
          Syntax.LiftedCons
            { startPosition = ()
            }
        nonEmpty Constructor.Cons1 = builtin ":|"
        tuplex count _ =
          Syntax.Tupling
            { startPosition = (),
              count = count - 1
            }
        ordering Constructor.LT = builtin "LT"
        ordering Constructor.EQ = builtin "EQ"
        ordering Constructor.GT = builtin "GT"
        ratio Constructor.MakeRatio = builtin ":%"
        io Constructor.MakeIO = builtin "IO"
        sized = builtin
        builtin name =
          Syntax.Lifted
            { startPosition = (),
              lifted = () :@ hazy := ConstructorIdentifier (constructorIdentifier $ pack name)
            }
    Type2.Arrow ->
      Syntax.Arrow
        { startPosition = ()
        }
    Type2.List ->
      Syntax.Listing
        { startPosition = ()
        }
    Type2.Tuple count ->
      Syntax.Tupling
        { startPosition = (),
          count = count - 1
        }
    Type2.NonEmpty -> builtin "NonEmpty"
    Type2.Bool -> builtin "Bool"
    Type2.Char -> builtin "Char"
    Type2.ST -> builtin "ST"
    Type2.IO -> builtin "IO"
    Type2.Ptr -> builtin "Ptr"
    Type2.Pointer -> builtin "Pointer"
    Type2.FunPtr -> builtin "FunPtr"
    Type2.Int8 -> builtin "Int8"
    Type2.Int16 -> builtin "Int16"
    Type2.Int32 -> builtin "Int32"
    Type2.Int64 -> builtin "Int64"
    Type2.Word -> builtin "Word"
    Type2.Word8 -> builtin "Word8"
    Type2.Word16 -> builtin "Word16"
    Type2.Word32 -> builtin "Word32"
    Type2.Word64 -> builtin "Word64"
    Type2.RealWorld -> builtin "RealWorld"
    Type2.AnonymousForall -> builtin "Newtype"
    Type2.AnonymousExists -> builtin "Exists"
    Type2.Integer -> builtin "Integer"
    Type2.Int -> builtin "Int"
    Type2.Ratio -> builtin "Ratio"
    Type2.Float -> builtin "Float"
    Type2.Double -> builtin "Double"
    Type2.UnboxedInt -> builtin "Int#"
    Type2.UnboxedDouble -> builtin "Double#"
    Type2.Num -> builtin "Num"
    Type2.Enum -> builtin "Enum"
    Type2.Bounded -> builtin "Bounded"
    Type2.Eq -> builtin "Eq"
    Type2.Ord -> builtin "Ord"
    Type2.Real -> builtin "Real"
    Type2.Integral -> builtin "Integral"
    Type2.Ix -> builtin "Ix"
    Type2.Fractional -> builtin "Fractional"
    Type2.Floating -> builtin "Floating"
    Type2.RealFrac -> builtin "RealFrac"
    Type2.RealFloat -> builtin "RealFloat"
    Type2.Functor -> builtin "Functor"
    Type2.Foldable -> builtin "Foldable"
    Type2.Traversable -> builtin "Traversable"
    Type2.Applicative -> builtin "Applicative"
    Type2.Monad -> builtin "Monad"
    Type2.MonadFail -> builtin "MonadFail"
    Type2.Semigroup -> builtin "Semigroup"
    Type2.Monoid -> builtin "Monoid"
    Type2.Show -> builtin "Show"
    Type2.Read -> builtin "Read"
    Type2.Ordering -> builtin "Ordering"
    Type2.Lazy -> builtin "Lazy"
    Type2.Strict -> builtin "Strict"
    Type2.Every -> builtin "Every"
    Type2.Boxed -> builtin "Boxed"
    Type2.RawInt -> builtin "RawInt"
    Type2.RawDouble -> builtin "RawDouble"
    Type2.NoFields -> builtin "NoFields"
    Type2.Fields -> builtin "Fields"
    Type2.Kept -> builtin "Kept"
    Type2.RegionJoin -> operator "\\/"
    Type2.RegionMeet -> operator "/\\"
    Type2.RegionXor -> operator "<+>"
    Type2.RegionNot -> builtin "Not"
    Type2.STArrow -> builtin "STArrow"
    Type2.RegionNone -> builtin "Nowhere"
    Type2.RegionAll -> builtin "Everywhere"
    Type2.MultiplicityOne -> builtin "One"
    Type2.MultiplicityMany -> builtin "Many"
    Type2.MultiplicityJoin -> builtin "MultMul"
    Type2.MultiplicityMeet -> builtin "MultMin"
    Type2.MultiplicityXor -> builtin "MultXor"
    Type2.MultiplicityNot -> builtin "MultNot"
    where
      builtin name =
        Syntax.Constructor
          { startPosition = (),
            constructor = () :@ hazy :=. constructorIdentifier (pack name)
          }
      operator name =
        Syntax.Constructor
          { startPosition = (),
            constructor = () :@ hazy :=. operatorType (pack name)
          }
  List {element} ->
    Syntax.List
      { startPosition = (),
        element = label context element
      }
  Tuple {elements} ->
    Syntax.Tuple
      { startPosition = (),
        elements = fmap (label context) elements
      }
  Call {function = Call {function = Call {function = Constructor {constructor = Type2.STArrow}, argument = parameter}, argument = region}, argument = result} ->
    Syntax.RegionFunction
      { startPosition = (),
        parameter = label context parameter,
        operatorPosition = (),
        region = label context region,
        result = label context result
      }
  Call {function = Call {function = Constructor {constructor}, argument = left}, argument = right}
    | Just (name, precedence) <- regionOperator constructor ->
        Syntax.Operator
          { startPosition = (),
            -- The printer brackets an operator on the left.
            left = label context left,
            typeOperator = () :@ hazy :=. operatorType (pack name),
            right = case (right, label context right) of
              -- The operators are all to the right, so the same one on the
              -- right needs no brackets, and nor does one that binds more
              -- tightly. Or and exclusive or bind as tightly as each other,
              -- and are bracketed when they are mixed, to be read easily.
              ( Call {function = Call {function = Constructor {constructor = inner}}},
                Syntax.Operator {left, typeOperator, right}
                )
                  | Just (_, precedence') <- regionOperator inner,
                    inner == constructor || precedence' > precedence ->
                      TypeInfix.Operator {startPosition = (), left, typeOperator, right}
              (_, labeled) -> TypeInfix.Type labeled
          }
  Call {function, argument} ->
    Syntax.Call
      { startPosition = (),
        function = label context function,
        argument = label context argument
      }
  Function {parameter, multiplicity, result} ->
    Syntax.Function
      { startPosition = (),
        parameter = label context parameter,
        operatorPosition = (),
        multiplicity = labelMultiplicity context multiplicity,
        result = label context result
      }
  StrictFunction {parameter, multiplicity, result} ->
    Syntax.StrictFunction
      { startPosition = (),
        parameter = label context parameter,
        operatorPosition = (),
        multiplicity = labelMultiplicity context multiplicity,
        result = label context result
      }
  SchemeFunction {parameterScheme, multiplicity, result} ->
    Syntax.SchemeFunction
      { startPosition = (),
        parameterScheme = labelScheme context parameterScheme,
        operatorPosition = (),
        multiplicity = labelMultiplicity context multiplicity,
        result = label context result
      }
  Anonymous {existential, inner} ->
    Syntax.Anonymous {startPosition = (), existential, inner = label context inner}
  Quantified {scheme} ->
    Syntax.Quantified
      { startPosition = (),
        scheme = labelScheme context scheme
      }
  LiftedList {items} ->
    Syntax.LiftedList
      { startPosition = (),
        items = label context <$> items
      }
  Type {universe} ->
    Syntax.Type
      { startPosition = (),
        universe = label context universe
      }
  Constraint {} ->
    Syntax.Constructor
      { startPosition = (),
        constructor = () :@ hazy :=. constructorIdentifier (pack "Constraint")
      }
  Small {} ->
    Syntax.Constructor
      { startPosition = (),
        constructor = () :@ hazy :=. constructorIdentifier (pack "Small")
      }
  Large {} ->
    Syntax.Constructor
      { startPosition = (),
        constructor = () :@ hazy :=. constructorIdentifier (pack "Large")
      }
  Universe {} ->
    Syntax.Constructor
      { startPosition = (),
        constructor = () :@ hazy :=. constructorIdentifier (pack "Universe")
      }
  SmallType {} ->
    Syntax.Constructor
      { startPosition = (),
        constructor = () :@ hazy :=. constructorIdentifier (pack "Type")
      }
  Represented {representation} ->
    Syntax.Call
      { startPosition = (),
        function =
          Syntax.Constructor
            { startPosition = (),
              constructor = () :@ hazy :=. constructorIdentifier (pack "TYPE")
            },
        argument = label context representation
      }
  Representation {} ->
    Syntax.Constructor
      { startPosition = (),
        constructor = () :@ hazy :=. constructorIdentifier (pack "Representation")
      }
  Levity {} ->
    Syntax.Constructor
      { startPosition = (),
        constructor = () :@ hazy :=. constructorIdentifier (pack "Levity")
      }
  Multiplicity {} ->
    Syntax.Constructor
      { startPosition = (),
        constructor = () :@ hazy :=. constructorIdentifier (pack "Multiplicity")
      }
  where
    -- A builtin is written as a program writes it, without a module.
    hazy = Local

-- |
-- The multiplicity of an arrow as it is written: none for @Many@, @%1@ for
-- @One@, and @%m@ for any other.
labelMultiplicity :: Label.Context scope -> Strict.Maybe (Type unit Resolve scope) -> Maybe (Syntax.Multiplicity ())
labelMultiplicity context = \case
  Strict.Nothing -> Nothing
  Strict.Just Constructor {constructor = Type2.MultiplicityMany} -> Nothing
  Strict.Just Constructor {constructor = Type2.MultiplicityOne} -> Just (Syntax.Linear ())
  Strict.Just multiplicity -> Just (Syntax.Multiplicity () (label context multiplicity))

-- |
-- The name and precedence of an operator of regions, which are all to the
-- right, as "Semantic.Resolve.Builtin" makes them.
regionOperator :: Type2.Index scope -> Maybe (String, Int)
regionOperator = \case
  Type2.RegionJoin -> Just ("\\/", 2)
  Type2.RegionMeet -> Just ("/\\", 3)
  Type2.RegionXor -> Just ("<+>", 2)
  _ -> Nothing

-- |
-- A scheme as syntax, its variables named as it names them.
labelScheme :: Label.Context scope -> Scheme unit Resolve scope -> Syntax.Scheme ()
labelScheme context@Label.Context {terms, locals, types} Scheme {implicit, parameters, constraints, result}
  | implicit = Syntax.Scheme.Implicit {startPosition = (), constraints = constraints', result = result'}
  | otherwise =
      Syntax.Scheme.Explicit
        { startPosition = (),
          parameters = (\TypePattern {name, kind} -> Syntax.TypePattern.TypePattern {position = (), name, kind = label inner <$> kind}) <$> parameters,
          constraints = constraints',
          result = result'
        }
  where
    inner =
      Label.Context
        { terms = Term.Table.Local terms,
          locals = Local.Table.Local ((\TypePattern {name} -> Label.LocalBinding {name}) <$> Strict.Vector.toLazy parameters) locals,
          types = Type.Table.Local types
        }
    result' = label inner result
    constraints' = case constraints of
      Semantic.Constraints required -> Syntax.Constraints.Constraints (labelConstraint <$> required)
      Semantic.Value {levity} -> Syntax.Constraints.Value {levity = label context levity}
      Semantic.Lazy -> Syntax.Constraints.Lazy
      Semantic.Strict -> Syntax.Constraints.Strict
    labelConstraint = \case
      Constraint.Constraint {classx, head, arguments} ->
        Syntax.Constraint.Constraint
          { startPosition = (),
            classVariable = case label context (Constructor {startPosition = (), constructorPosition = (), constructor = classx, synonym = NoSynonym}) of
              Syntax.Constructor {constructor} -> constructor
              _ -> error "a class that is not named as a type",
            typeVariable = () :@ Label.LocalBinding.name (Strict.Vector.toLazy parameters' Vector.! head),
            arguments = label inner <$> arguments
          }
      Constraint.Equality {left, right} ->
        Syntax.Constraint.Equality
          { startPosition = (),
            left = label inner left,
            right = label inner right
          }
      Constraint.Parameter {name, scheme} ->
        Syntax.Constraint.Parameter
          { startPosition = (),
            name = () :@ name,
            scheme = labelScheme inner scheme
          }
    parameters' = (\TypePattern {name} -> Label.LocalBinding {name}) <$> parameters
