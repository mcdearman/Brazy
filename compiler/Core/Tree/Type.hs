-- |
-- Types of Core, kinds and levities among them. While the type checker
-- works they may hold its logical variables; a 'Type' holds none. Also the
-- simplifying of checked types into Core, which expands type synonyms.
module Core.Tree.Type where

import Core.Substitute (Category (..))
import qualified Core.Substitute as Substitute
import {-# SOURCE #-} Core.Tree.Forall (ForallOver)
import {-# SOURCE #-} qualified Core.Tree.Forall as Forall
import qualified Core.Type.Show as Core (Show (..))
import qualified Core.Type.Substitute as Type.Substitute
import qualified Data.Strict.Maybe as Strict
import qualified Data.Vector.Strict as Strict.Vector
import Data.Void (Void)
import qualified Semantic.Index.Constructor as Constructor
import Semantic.Index.Local (Index)
import qualified Semantic.Index.Local as Local
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Singleton (Singleton))
import qualified Semantic.Scope as Scope
import qualified Semantic.Shift as Shift
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import qualified Semantic.Tree.Type as Solved

type Type = TypeF Void

data TypeF logical scope
  = Logical !logical
  | Variable !(Local.Index scope)
  | Constructor !(Type2.Index scope)
  | Call !(TypeF logical scope) !(TypeF logical scope)
  | -- | A function: its multiplicity, its parameter and what it gives. The
    -- multiplicity is a type of kind 'Multiplicity': @One@ for a linear
    -- function, @a %1 -> b@, which uses its argument exactly once, @Many@
    -- for a plain one, @a -> b@, or a variable or a Boolean expression of
    -- them, as for @a %m -> b@. It is the only thing on the arrow beside
    -- the parameter: how the argument is given is the parameter's scheme,
    -- and how a value is represented is its kind. Nothing is made of the
    -- multiplicity once the program is checked.
    Function !(TypeF logical scope) !(TypeF logical scope) !(TypeF logical scope)
  | -- | A function whose parameter has a scheme of its own, as a signature
    -- gives it: @(forall a. a -> a) -> b@, @(forall a. Num a => a) -> b@, or
    -- @~!s a -> b@ for a levity @s@. The scheme says how the argument is
    -- given, as a constructor's field says how it is held: a value at its
    -- levity, or, if it requires something, by name, as a function of the
    -- evidence for that. A function whose parameter is a plain lazy type is
    -- a 'Function', and one whose parameter is a plain strict type is the
    -- builtin @!a -> b@, never this. Its multiplicity is first, as for a
    -- 'Function'.
    SchemeFunction !(TypeF logical scope) !(ForallOver TypeF logical scope) !(TypeF logical scope)
  | -- | A type with a @forall@ of its own, where a type goes: what a
    -- function gives, @Int -> forall a. a -> a@, or what a type is given,
    -- @[forall a. a -> a]@, as Quick Look lets a type variable be. A value
    -- of it is held as a constructor holds a field of that scheme. A plain
    -- function whose parameter is one is the same as a 'SchemeFunction'.
    Quantified !(ForallOver TypeF logical scope)
  | Type !(TypeF logical scope)
  | Constraint
  | -- | The universe of the types whose values are kept the way the
    -- representation says: @Type (Small r)@ is written @TYPE r@, and @Type@
    -- is @TYPE Boxed@.
    Small !(TypeF logical scope)
  | Large
  | Universe
  | Levity
  | -- | The kind of multiplicities, which has @One@ and @Many@ in it.
    Multiplicity
  | -- | The kind of regions: the @s@ of @ST s a@, @Pointer s a@ and
    -- @a -[s]> b@, and what @\\/@, @/\\@, @<+>@, @Not@, @Nowhere@ and
    -- @Everywhere@ make. No value is of a type of this kind.
    Region
  | -- | The kind of representations: of @Boxed@, @RawInt@ and the rest.
    Representation

infixl 9 `Call`

instance Core.Show TypeF where
  showsPrec = showsPrec

instance (Show logical) => Show (TypeF logical scope) where
  showsPrec p = \case
    Logical logical -> showParen (p > 10) $ showString "Logical " . showsPrec 11 logical
    Variable variable -> showParen (p > 10) $ showString "Variable " . showsPrec 11 variable
    Constructor index -> showParen (p > 10) $ showString "Constructor " . showsPrec 11 index
    Call function argument ->
      showParen (p > 10) $
        showString "Call "
          . showsPrec 11 function
          . showString " "
          . showsPrec 11 argument
    Function multiplicity parameter result ->
      showParen (p > 10) $
        showString "Function "
          . showsPrec 11 multiplicity
          . showString " "
          . showsPrec 11 parameter
          . showString " "
          . showsPrec 11 result
    SchemeFunction multiplicity scheme result ->
      showParen (p > 10) $
        showString "SchemeFunction "
          . showsPrec 11 multiplicity
          . showString " "
          . showsPrec 11 scheme
          . showString " "
          . showsPrec 11 result
    Quantified scheme -> showParen (p > 10) $ showString "Quantified " . showsPrec 11 scheme
    Type universe -> showParen (p > 10) $ showString "Type " . showsPrec 11 universe
    Constraint -> showString "Constraint"
    Small representation -> showParen (p > 10) $ showString "Small " . showsPrec 11 representation
    Large -> showString "Large"
    Universe -> showString "Universe"
    Levity -> showString "Levity"
    Multiplicity -> showString "Multiplicity"
    Region -> showString "Region"
    Representation -> showString "Representation"

instance (Eq logical) => Eq (TypeF logical scope) where
  Logical logical1 == Logical logical2 = logical1 == logical2
  Variable variable1 == Variable variable2 = variable1 == variable2
  Constructor index1 == Constructor index2 = index1 == index2
  Call function1 argument1 == Call function2 argument2 =
    function1 == function2 && argument1 == argument2
  Function multiplicity1 function1 argument1 == Function multiplicity2 function2 argument2 =
    multiplicity1 == multiplicity2 && function1 == function2 && argument1 == argument2
  SchemeFunction multiplicity1 scheme1 result1 == SchemeFunction multiplicity2 scheme2 result2 =
    multiplicity1 == multiplicity2 && Forall.equal scheme1 scheme2 && result1 == result2
  Quantified scheme1 == Quantified scheme2 = Forall.equal scheme1 scheme2
  Type universe1 == Type universe2 = universe1 == universe2
  Constraint == Constraint = True
  Small representation1 == Small representation2 = representation1 == representation2
  Large == Large = True
  Universe == Universe = True
  Levity == Levity = True
  Multiplicity == Multiplicity = True
  Region == Region = True
  Representation == Representation = True
  _ == _ = False

instance Shift0.Functor (TypeF logical) where
  map = Shift.mapDefault

instance Shift.Functor (TypeF logical) where
  map category = \case
    Logical logical -> Logical logical
    Variable index -> Variable (Shift.map category index)
    Constructor index -> Constructor (Shift.map category index)
    Call function argument -> Call (Shift.map category function) (Shift.map category argument)
    Function multiplicity parameter result ->
      Function (Shift.map category multiplicity) (Shift.map category parameter) (Shift.map category result)
    SchemeFunction multiplicity scheme result ->
      SchemeFunction (Shift.map category multiplicity) (Shift.map category scheme) (Shift.map category result)
    Quantified scheme -> Quantified (Shift.map category scheme)
    Type universe -> Type (Shift.map category universe)
    Constraint -> Constraint
    Small representation -> Small (Shift.map category representation)
    Large -> Large
    Universe -> Universe
    Levity -> Levity
    Multiplicity -> Multiplicity
    Region -> Region
    Representation -> Representation

instance (Show logical) => Scope.Show (TypeF logical) where
  showsPrec = showsPrec

instance (logical ~ Void) => Substitute.Functor (TypeF logical) where
  map = Type.Substitute.mapDefault

instance Type.Substitute.Functor TypeF where
  map category = \case
    Logical logical -> Logical (Type.Substitute.mapType category logical)
    Variable index
      | Strict.Just typex <- Substitute.lookupLocal (Type.Substitute.category category) index -> typex
      | otherwise -> Variable $ Shift.map (Type.Substitute.general category) index
    Constructor index -> Constructor (Shift.map (Type.Substitute.general category) index)
    Call function argument ->
      Call
        (Type.Substitute.map category function)
        (Type.Substitute.map category argument)
    Function multiplicity parameter result ->
      Function (Type.Substitute.map category multiplicity) (Type.Substitute.map category parameter) (Type.Substitute.map category result)
    SchemeFunction multiplicity scheme result ->
      SchemeFunction (Type.Substitute.map category multiplicity) (Type.Substitute.map category scheme) (Type.Substitute.map category result)
    Quantified scheme -> Quantified (Type.Substitute.map category scheme)
    Type universe -> Type (Type.Substitute.map category universe)
    Constraint -> Constraint
    Small representation -> Small (Type.Substitute.map category representation)
    Large -> Large
    Universe -> Universe
    Levity -> Levity
    Multiplicity -> Multiplicity
    Region -> Region
    Representation -> Representation

-- |
-- The logical variables of a type, wherever they are in it, in what a
-- scheme in it is made of too.
logicals :: TypeF logical scope -> [logical]
logicals = \case
  Logical logical -> [logical]
  Variable {} -> []
  Constructor {} -> []
  Call function argument -> logicals function ++ logicals argument
  Function multiplicity parameter result -> logicals multiplicity ++ logicals parameter ++ logicals result
  SchemeFunction multiplicity scheme result -> logicals multiplicity ++ Forall.logicals scheme ++ logicals result
  Quantified scheme -> Forall.logicals scheme
  Type universe -> logicals universe
  Constraint -> []
  Small representation -> logicals representation
  Large -> []
  Universe -> []
  Levity -> []
  Multiplicity -> []
  Region -> []
  Representation -> []

infixl 9 #

(#) :: TypeF logical scope -> TypeF logical scope -> TypeF logical scope
(#) = Call

infixr 0 -#>

-- | A plain function, whose multiplicity is @Many@.
(-#>) :: TypeF logical scope -> TypeF logical scope -> TypeF logical scope
(-#>) = Function many

-- | The multiplicities of a linear function and of a plain one.
one, many :: TypeF logical scope
one = Constructor Type2.MultiplicityOne
many = Constructor Type2.MultiplicityMany

multiplicity :: TypeF logical scope
multiplicity = Multiplicity

region :: TypeF logical scope
region = Region

variable :: Index scope -> TypeF logical scope
variable = Variable

constructor :: Type2.Index scope -> TypeF logical scope
constructor = Constructor

arrow :: TypeF logical scope
arrow = Constructor Type2.Arrow

listing :: TypeF logical scope
listing = Constructor Type2.List

list :: TypeF logical scope -> TypeF logical scope
list = Call (Constructor Type2.List)

tupling :: Int -> TypeF logical scope
tupling size = Constructor (Type2.Tuple size)

bool :: TypeF logical scope
bool = Constructor Type2.Bool

char :: TypeF logical scope
char = Constructor Type2.Char

typex :: TypeF logical scope
typex = Type small

kind :: TypeF logical scope
kind = Type Large

typeWith :: TypeF logical scope -> TypeF logical scope
typeWith = Type

small :: TypeF logical scope
small = Small boxed

-- |
-- The kind of the types whose values are kept as a representation says.
represented :: TypeF logical scope -> TypeF logical scope
represented = Type . Small

large :: TypeF logical scope
large = Large

universe :: TypeF logical scope
universe = Universe

representation :: TypeF logical scope
representation = Representation

-- |
-- How a value that a pointer is held to is kept: a value of any type an
-- ordinary type variable may be.
boxed :: TypeF logical scope
boxed = Constructor Type2.Boxed

constraint :: TypeF logical scope
constraint = Constraint

levity :: TypeF logical scope
levity = Levity

strict, lazy :: TypeF logical scope
strict = Constructor Type2.Strict
lazy = Constructor Type2.Lazy

simplify :: Solved.Type position Check scope -> Type scope
simplify typex = simplifyWith typex []

simplifyWith :: Solved.Type position Check scope -> [Type scope] -> Type scope
simplifyWith Solved.Constructor {constructor, synonym} arguments = case synonym of
  Solved.Synonym length synonym -> foldl Call (Type.Substitute.map category synonym) kept
    where
      erased = take length arguments
      kept = drop length arguments
      targets = Substitute.Types $ Strict.Vector.fromList erased
      category = Type.Substitute.lift $ SubstituteLocal Shift.Id targets Singleton
  Solved.NoSynonym -> foldl Call (Constructor constructor) arguments
simplifyWith Solved.Call {function, argument} arguments =
  simplifyWith function (simplify argument : arguments)
simplifyWith typex arguments@(_ : _) =
  foldl Call (simplify typex) arguments
simplifyWith typex [] = case typex of
  Solved.Variable {variable} -> Variable variable
  Solved.Tuple {elements} ->
    foldl Call (Constructor $ Type2.Tuple (length elements)) (fmap simplify elements)
  Solved.Function {parameter, multiplicity, result} -> case simplify parameter of
    -- A parameter with a forall of its own is a parameter with a scheme.
    Quantified scheme -> SchemeFunction (simplifyMultiplicity multiplicity) scheme (simplify result)
    parameter -> Function (simplifyMultiplicity multiplicity) parameter (simplify result)
  Solved.StrictFunction {parameter, multiplicity, result} ->
    Forall.strictFunction (simplifyMultiplicity multiplicity) (simplify parameter) (simplify result)
  Solved.SchemeFunction {parameterScheme, multiplicity, result} ->
    Forall.function (simplifyMultiplicity multiplicity) (Forall.simplify parameterScheme) (simplify result)
  Solved.Quantified {scheme} -> Forall.quantified (Forall.simplify scheme)
  Solved.Anonymous {existential, inner} ->
    Constructor (if existential then Type2.AnonymousExists else Type2.AnonymousForall) `Call` simplify inner
  Solved.List {element} -> Constructor Type2.List `Call` simplify element
  Solved.LiftedList {items} ->
    let nil = Constructor (Type2.Lifted Constructor.nil)
        cons head tail =
          Constructor (Type2.Lifted Constructor.cons) `Call` head `Call` tail
     in foldr (cons . simplify) nil items
  Solved.SmallType {} -> Type small
  Solved.Represented {representation} -> represented (simplify representation)
  Solved.Constraint {} -> Constraint
  Solved.Levity {} -> Levity
  Solved.Multiplicity {} -> Multiplicity
  Solved.Region {} -> Region
  Solved.Representation {} -> Representation

-- |
-- The multiplicity written on an arrow, which is @Many@ where none is.
simplifyMultiplicity :: Strict.Maybe (Solved.Type position Check scope) -> Type scope
simplifyMultiplicity = \case
  Strict.Nothing -> many
  Strict.Just multiplicity -> simplify multiplicity
