-- |
-- The errors the compiler reports in a program it is given. Each kind of
-- error is a function that throws a 'HazyError': its kind ('Type'), where
-- it is, other places it is about, and a message. 'fail' prints an error
-- and exits; 'allow' lets a run that expects a kind of error
-- (@--debug-fail@) pass when that kind is thrown. The names of what the
-- lexer and parser expect to find are here too.
module Error
  ( HazyError (..),
    Type,
    types,
    report,
    fail,
    allow,
    digit,
    octal,
    hexadecimal,
    integer,
    decimal,
    string,
    pathCharacter,
    endOfFile,
    nonSymbol,
    newline,
    character,
    stringCharacter,
    whitespace,
    whitespaceNoLine,
    variableIdentifier,
    qualifiedVariableIdentifier,
    constructorIdentifier,
    qualifiedConstructorIdentifier,
    variableSymbol,
    qualifiedVariableSymbol,
    constructorSymbol,
    qualifiedConstructorSymbol,
    typeOperator,
    moduleIdentifier,
    braceIdentionError,
    parenIdentionError,
    bracketIdentionError,
    pragmaIdentionError,
    Position,
    locate,
    expected,
    missingMethodEntry,
    missingVariableEntry,
    missingConstructorDeclaration,
    missingTypeDeclaration,
    duplicateVariableEntries,
    duplicateConstructorEntries,
    duplicateTypeEntries,
    duplicateMethodEntries,
    duplicateFixityEntries,
    duplicateAnnotationEntries,
    duplicateFieldEntries,
    duplicateModuleEntries,
    duplicateUnorderedEntries,
    mismatchedModuleNames,
    moduleNotFound,
    moduleNotInScope,
    variableNotInScope,
    typeNotInScope,
    constructorNotInScope,
    fieldNotInScope,
    cannotTurnoffExtension,
    mismatchSelectors,
    unstableImports,
    unstableShadowing,
    orderDependentUsage,
    cyclicalImports,
    unificationError,
    strictnessMismatch,
    representationError,
    varyingRepresentation,
    nonUniqueConstraints,
    constraintError,
    escapingType,
    refiningBinding,
    illegalInstanceClass,
    illegalInstanceData,
    illegalFixity,
    constraintNonLocal,
    illegalConstraint,
    mismatchSelectorTypes,
    badRunSTCall,
    overlappingInstances,
    regionInstance,
    patternInMethod,
    patternInInstance,
    notClassMethod,
    instanceForNonClass,
    unneededFieldQualification,
    occurenceError,
    cyclicalTypeChecking,
    mismatchedConstructorArguments,
    universeMustBeSmall,
    uncheckable,
    invalidNewtype,
    invalidStruct,
    maskError,
    orphanInstance,
    improperBindingGroup,
    cannotDerive,
    derivingMade,
    derivingHidden,
    partialSynonym,
    derivingNonEnum,
    strictDeclaration,
    nestedStrictness,
    schemeParametersOff,
    strictValueForm,
    strictRecursive,
    clausePastForall,
    schemeParametersMissing,
    schemeParametersBare,
    schemeParametersUnbound,
    schemeParametersHeld,
    schemeParametersTaken,
    constrainedLevity,
    lazyUnboxed,
    lazyUnboxedField,
    linearUnused,
    linearUsedMore,
    linearBranches,
    linearPattern,
    linearUnder,
    inlineUnknown,
    inlineRecursive,
    unsupportedFeatureRunST,
    unsupportedFeatureConstraintedTypeDefaulting,
    unsupportedFeatureStrictFunctions,
    unsupportedFeatureGADTs,
    superclassEquality,
    unsupportedForeignType,
    unsupportedForeignEntity,
  )
where

import Control.Exception (Exception, throw)
import Data.List (intersperse, nub)
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Text.Lazy as Lazy (Text)
import qualified Data.Text as Text (pack)
import qualified Data.Text.Lazy as Lazy.Text (toStrict)
import Data.Text.Lazy.Builder (Builder, fromString, fromText, toLazyText)
import qualified Diagnostics
import Syntax.ParserCombinator
  ( Position,
    column,
    file,
    line,
  )
import System.Exit (exitFailure)
import System.IO (hSetEncoding, stdout, utf8)
import Prelude hiding (fail)

-- |
-- An error in the program being compiled: its kind, where it is, the other
-- places it is about, and what to say. Errors are thrown from pure code and
-- caught by whoever started the compiler.
data HazyError = HazyError !Type !Position [Position] Lazy.Text
  deriving (Show)

instance Exception HazyError

-- |
-- An error as the diagnostics library takes it.
report :: HazyError -> Diagnostics.Report
report (HazyError typex position others message) =
  Diagnostics.Report
    { Diagnostics.code = Just (Text.pack (show typex)),
      Diagnostics.message = Lazy.Text.toStrict message,
      Diagnostics.location = location position,
      Diagnostics.related = [(location other, Text.pack "also here") | other <- others]
    }
  where
    location position =
      Diagnostics.Location
        { Diagnostics.file = file position,
          Diagnostics.line = line position,
          Diagnostics.column = column position
        }

fail :: HazyError -> IO ()
fail error = do
  let reports = [report error]
  sources <- Diagnostics.load reports
  hSetEncoding stdout utf8
  Diagnostics.print stdout sources reports
  exitFailure

allow :: Type -> HazyError -> IO ()
allow typex' error@(HazyError typex _ _ _)
  | typex == typex' = pure ()
  | otherwise = throw error

digit = fromString "digit"

octal = fromString "octal"

hexadecimal = fromString "hexadecimal"

integer = fromString "integer"

decimal = fromString "decimal"

string = fromString "string"

pathCharacter = fromString "path character"

endOfFile = fromString "end of file"

nonSymbol = fromString "non symbol"

newline = fromString "newline"

character = fromString "character"

stringCharacter = fromString "string character"

whitespace = fromString "whitespace"

whitespaceNoLine = fromString "non-line whitespace"

annotation = fromString "annotation"

variable = fromString "variable"

fixity = fromString "fixity"

variableIdentifier = fromString "variable identifier"

qualifiedVariableIdentifier = fromString "qualified variable identifier"

constructor = fromString "constructor"

constructorIdentifier = fromString "constructor identifier"

qualifiedConstructorIdentifier = fromString "qualified constructor identifier"

variableSymbol = fromString "variable symbol"

qualifiedVariableSymbol = fromString "qualified variable symbol"

constructorSymbol = fromString "constructor symbol"

qualifiedConstructorSymbol = fromString "qualified constructor symbol"

typeOperator = fromString "type operator"

moduleIdentifier = fromString "module identifier"

field = fromString "field"

method = fromString "method"

typex = fromString "type"

braceIdentionError = fromString "brace indentation error"

parenIdentionError = fromString "parenthesis indentation error"

bracketIdentionError = fromString "bracket indentation error"

pragmaIdentionError = fromString "bracket indentation error"

modulex = fromString "module"

languagePragma = fromString "language pragma"

unorderedPragma = fromString "unordered pragma"

locate :: Position -> Builder
locate position =
  mconcat
    [ fromText (file position),
      fromString ":",
      fromString (show (line position)),
      fromString ":",
      fromString (show (column position))
    ]

data Type
  = Expected
  | MissingVariableDeclaration
  | MissingMethodDeclaration
  | MissingConstructorDeclaration
  | MissingTypeDeclaration
  | DuplicateVariableEntries
  | DuplicateFixityEntries
  | DuplicateAnnotationEntries
  | DuplicateConstructorEntries
  | DuplicateMethodEntries
  | DuplicateFieldEntries
  | DuplicateTypeEntries
  | DuplicateModuleEntries
  | DuplicateUnordereds
  | MismatchModuleNames
  | ModuleNotFound
  | ModuleNotInScope
  | VariableNotInScope
  | TypeNotInScope
  | ConstructorNotInScope
  | FieldNotInScope
  | CannotTurnOffExtension
  | MismatchSelectors
  | UnstableImport
  | UnstableShadowing
  | OrderDependentUsage
  | CyclicalImports
  | UnificationError
  | RepresentationError
  | VaryingRepresentation
  | NonUniqueConstraints
  | ConstraintError
  | EscapingType
  | RefiningBinding
  | IllegalInstanceClass
  | IllegalInstanceData
  | IllegalFixity
  | RecordSyntaxOnBuiltin
  | MismatchedSelectorTypes
  | ConstraintNonLocal
  | IllegalConstraint
  | BadRunSTCall
  | OverlappingInstances
  | PatternInMethod
  | PatternInInstance
  | NotClassMethod
  | InstanceForNonClass
  | UnneededFieldQualification
  | OccurenceError
  | CyclicalTypeChecking
  | MismatchedConstructorArguments
  | UniverseMustBeSmall
  | Uncheckable
  | InvalidStruct
  | InvalidNewtype
  | Mismask
  | OrphanInstance
  | ImproperBindingGroup
  | UnsupportedFeature
  | CannotDerive
  | PartialSynonym
  | DerivingNonEnum
  | StrictDeclaration
  | NestedStrictness
  | StrictValueForm
  | StrictRecursive
  | ClausePastForall
  | SchemeParameters
  | ConstrainedLevity
  | LazyUnboxed
  | NonLinear
  | LinearPattern
  | InvalidInline
  | SuperclassEquality
  | RegionInstance
  deriving (Show, Eq, Enum, Bounded)

types :: Map String Type
types = Map.fromList [(show error, error) | error <- [minBound .. maxBound]]

errorAt :: Type -> Position -> Builder -> a
errorAt typex position = errorAlso typex position []

-- |
-- An error that is about other places as well.
errorAlso :: Type -> Position -> [Position] -> Builder -> a
errorAlso typex position others message = throw $ HazyError typex position others (toLazyText message)

expected :: Position -> [Builder] -> Builder -> a
expected position expect found = errorAt Expected position (mconcat builders)
  where
    builders =
      [ fromString "expected ",
        many,
        mconcat tokens,
        fromString " but found ",
        found
      ]
    -- Two alternatives that start with the same token each expect it, so
    -- each is said once, where it is first expected.
    distinct = nub expect
    tokens = intersperse (fromString ", ") distinct
    many = case distinct of
      [_] -> mempty
      _ -> fromString "one of "

missingDeclaration :: Type -> Builder -> Position -> a
missingDeclaration typex brand position =
  errorAt typex position $
    mconcat
      [ fromString "missing ",
        brand,
        fromString " declaration"
      ]

missingVariableEntry = missingDeclaration MissingVariableDeclaration variable

missingMethodEntry = missingDeclaration MissingMethodDeclaration method

missingConstructorDeclaration = missingDeclaration MissingConstructorDeclaration constructor

missingTypeDeclaration = missingDeclaration MissingTypeDeclaration typex

duplicateEntries :: Type -> Builder -> [Position] -> a
duplicateEntries typex brand entries =
  errorAlso typex (head entries) (tail entries) (mconcat builders)
  where
    builders =
      [ fromString "duplicate ",
        brand,
        fromString " declarations at ",
        mconcat $ intersperse (fromString ", ") (locate <$> tail entries)
      ]

duplicateVariableEntries = duplicateEntries DuplicateVariableEntries variable

duplicateFixityEntries = duplicateEntries DuplicateFixityEntries fixity

duplicateAnnotationEntries = duplicateEntries DuplicateAnnotationEntries annotation

duplicateConstructorEntries = duplicateEntries DuplicateConstructorEntries constructor

duplicateMethodEntries = duplicateEntries DuplicateMethodEntries method

duplicateFieldEntries = duplicateEntries DuplicateFieldEntries field

duplicateTypeEntries = duplicateEntries DuplicateTypeEntries typex

duplicateModuleEntries = duplicateEntries DuplicateModuleEntries modulex

duplicateUnorderedEntries = duplicateEntries DuplicateUnordereds unorderedPragma

mismatchedModuleNames :: Position -> a
mismatchedModuleNames position = errorAt MismatchModuleNames position message
  where
    message = fromString "module name doesn't match file name"

moduleNotFound :: Position -> a
moduleNotFound position = errorAt ModuleNotFound position message
  where
    message = fromString "module not found"

notInScope :: Type -> Builder -> Position -> a
notInScope typex brand position = errorAt typex position (mconcat builders)
  where
    builders =
      [ brand,
        fromString " not in scope"
      ]

moduleNotInScope = notInScope ModuleNotInScope modulex

variableNotInScope = notInScope VariableNotInScope variable

typeNotInScope = notInScope TypeNotInScope typex

constructorNotInScope = notInScope ConstructorNotInScope constructor

fieldNotInScope = notInScope FieldNotInScope field

cannotTurnoffExtension :: Position -> Builder -> a
cannotTurnoffExtension position extension =
  errorAt CannotTurnOffExtension position (mconcat builders)
  where
    builders =
      [ fromString "cannot turn off ",
        extension
      ]

mismatchSelectors :: Position -> a
mismatchSelectors position = errorAt MismatchSelectors position $ fromString "mismatched selectors"

unstableImports :: [Position] -> a
unstableImports positions = errorAlso UnstableImport (head positions) (tail positions) $ mconcat builders
  where
    builders =
      [ fromString "at most one import may be unstable: ",
        mconcat $ intersperse (fromString ", ") $ map locate (tail positions)
      ]

unstableShadowing :: Position -> a
unstableShadowing position =
  errorAt UnstableShadowing position $ fromString "local unstable imports are not supported"

orderDependentUsage :: Position -> a
orderDependentUsage position =
  errorAt OrderDependentUsage position $ fromString "order dependent usage of record constructor"

cyclicalImports :: Position -> a
cyclicalImports position =
  errorAt CyclicalImports position $ fromString "unresolvable cyclical imports"

-- |
-- A strict function, @!a -> b@, where a lazy one, @a -> b@, is wanted, or
-- the other way round. They are different types, and a lambda makes one
-- into the other.
strictnessMismatch :: Position -> Builder -> Builder -> a
strictnessMismatch position left right =
  errorAt UnificationError position $ mconcat builders
  where
    builders =
      [ fromString "unification error: couldn't match `",
        left,
        fromString "` with `",
        right,
        fromString "`: a function that is given its argument evaluated, as !a -> b says, is not one that is given it as it is, a -> b; to use one where the other is wanted, call it in a lambda, as in \\x -> f x"
      ]

unificationError :: Position -> Builder -> Builder -> a
unificationError position left right =
  errorAt UnificationError position $ mconcat builders
  where
    builders =
      [ fromString "unification error: couldn't match `",
        left,
        fromString "` with `",
        right,
        fromString "`"
      ]

-- |
-- Two kinds of types whose values are kept in different ways.
representationError :: Position -> Builder -> Builder -> a
representationError position left right =
  errorAt RepresentationError position $ mconcat builders
  where
    builders =
      [ fromString "kind error: couldn't match `",
        left,
        fromString "` with `",
        right,
        fromString "`: the values of these types are kept in different ways. An ordinary type variable, a list, a tuple or a class is only given types of kind Type, whose values are boxed, and not Int#, Double# or a struct. Box the value first, as boxInt and boxDouble do, or hold it in a strict field of a data type"
      ]

-- |
-- A value whose type does not say how it is kept, where that has to be
-- known.
varyingRepresentation :: Position -> a
varyingRepresentation position =
  errorAt VaryingRepresentation position $
    fromString "how a value of this type is kept varies with a type variable, so the value cannot be bound, held or given to a function that takes it evaluated: it can only be what a function gives"

nonUniqueConstraints :: Position -> a
nonUniqueConstraints position =
  errorAt NonUniqueConstraints position $
    fromString
      "constraints include non-unique typeclass variable pair"

constraintError :: Position -> Builder -> a
constraintError position satify =
  errorAt ConstraintError position $ mconcat builders
  where
    builders =
      [ fromString "constraint error: unable to satisfy `",
        satify,
        fromString "`"
      ]

escapingType :: Position -> Builder -> a
escapingType position typex =
  errorAt EscapingType position $ mconcat builders
  where
    builders =
      [ fromString "escaping type: `",
        typex,
        fromString "`"
      ]

refiningBinding :: Position -> a
refiningBinding position =
  errorAt RefiningBinding position $
    fromString "a binding cannot match a constructor that hides a type or says what type it makes"

illegalInstanceClass :: Position -> a
illegalInstanceClass position =
  errorAt IllegalInstanceClass position $ fromString "illegal instance class"

illegalInstanceData :: Position -> a
illegalInstanceData position =
  errorAt IllegalInstanceData position $ fromString "illegal instance data"

illegalFixity :: Position -> a
illegalFixity position =
  errorAt IllegalFixity position $ fromString "illegal fixity"

constraintNonLocal position =
  errorAt ConstraintNonLocal position $ fromString "constraint with non local variable"

illegalConstraint :: Position -> a
illegalConstraint position =
  errorAt IllegalConstraint position $ fromString "illegal constraint"

-- |
-- A field that its constructors hold at types that cannot be made the same,
-- used where it would have to be one type: as a selector, or in a record
-- update. The second position is where the field is declared.
mismatchSelectorTypes :: Position -> Position -> a
mismatchSelectorTypes position declared =
  errorAlso MismatchedSelectorTypes position [declared] $
    fromString "mismatched selector types: the constructors hold this field at types that cannot be made the same, so it can only be built and matched, not selected or updated"

badRunSTCall :: Position -> b
badRunSTCall position =
  errorAt BadRunSTCall position $ fromString "bad runST call"

overlappingInstances :: [Position] -> a
overlappingInstances positions =
  errorAlso OverlappingInstances (head positions) (tail positions) (mconcat builders)
  where
    builders =
      [ fromString "overlapping instance definitions:",
        mconcat $ intersperse (fromString ", ") (locate <$> tail positions)
      ]

-- |
-- An instance for a region made with the operators of regions, such as
-- @Not s@, or for a multiplicity made with those of multiplicities.
regionInstance :: Position -> a
regionInstance position =
  errorAt RegionInstance position $
    fromString "an instance cannot be for a region made with \\/, /\\, <+> or Not, or a multiplicity made with MultMul, MultMin, MultXor or MultNot: such a type is a Boolean expression, so this head would match regions that another matches too (Not s is Nowhere where s is Everywhere), and which instance was used would depend on how the region was written; give instances for Nowhere and Everywhere, or require the class of the region in a context"

patternInMethod :: Position -> a
patternInMethod position = errorAt PatternInMethod position $ fromString "pattern in method definition"

patternInInstance :: Position -> a
patternInInstance position = errorAt PatternInInstance position $ fromString "pattern in instance definition"

notClassMethod :: Position -> a
notClassMethod position = errorAt NotClassMethod position $ fromString "instance definition not a class method"

instanceForNonClass :: Position -> a
instanceForNonClass position = errorAt InstanceForNonClass position $ fromString "instance declaration for non-class"

unneededFieldQualification :: Position -> a
unneededFieldQualification position =
  errorAt UnneededFieldQualification position $ fromString "unneed field qualification"

occurenceError :: Position -> Builder -> Builder -> a
occurenceError position infinite term =
  errorAt OccurenceError position $ mconcat builders
  where
    builders =
      [ fromString "occurance error: `",
        infinite,
        fromString "` appears in `",
        term,
        fromString "`"
      ]

cyclicalTypeChecking :: Position -> a
cyclicalTypeChecking position =
  errorAt CyclicalTypeChecking position $ fromString "cyclical type checking"

universeMustBeSmall :: Position -> a
universeMustBeSmall position = errorAt UniverseMustBeSmall position $ fromString "universe must be small"

uncheckable :: Position -> a
uncheckable position = errorAt Uncheckable position $ fromString "not typecheckable"

mismatchedConstructorArguments :: Position -> a
mismatchedConstructorArguments position =
  errorAt MismatchedConstructorArguments position $ fromString "mismatched number of constructor arguments"

invalidStruct :: Position -> a
invalidStruct position =
  errorAt InvalidStruct position $
    fromString "a struct has one constructor, written as data's is"

invalidNewtype :: Position -> a
invalidNewtype position = errorAt InvalidNewtype position $ fromString "Invalid newtype definition"

maskError :: Position -> Builder -> a
maskError position typex = errorAt Mismask position $ mconcat builders
  where
    builders =
      [ fromString "masking error: `",
        typex,
        fromString "` needs to have a precise type"
      ]

orphanInstance :: Position -> a
orphanInstance position = errorAt OrphanInstance position $ fromString "Orphan instance"

improperBindingGroup :: Position -> a
improperBindingGroup position = errorAt ImproperBindingGroup position $ fromString "improper binding group"

cannotDerive :: Position -> Builder -> a
cannotDerive position instancex = errorAt CannotDerive position $ mconcat builders
  where
    builders =
      [ fromString "cannot derive: ",
        instancex
      ]

derivingHidden :: Position -> a
derivingHidden position =
  errorAt CannotDerive position $
    fromString "cannot derive an instance that compares two values of a constructor that hides a type and requires something of it"

-- | Derived code that would make a value with a constructor that does not
-- make its type at the type's parameters.
derivingMade :: Position -> String -> a
derivingMade position className =
  errorAt CannotDerive position $
    fromString className
      <> fromString ": derived code cannot make a value with a constructor that makes its type at types of its own choosing, hides a type, or says two types are the same"

partialSynonym :: Position -> a
partialSynonym position = errorAt PartialSynonym position $ fromString "not enough type synonym arguments"

derivingNonEnum :: Position -> a
derivingNonEnum position = errorAt DerivingNonEnum position $ fromString "data type is not an enum"

strictDeclaration :: Position -> a
strictDeclaration position = errorAt StrictDeclaration position $ fromString "declarations cannot be strict"

strictValueForm :: Position -> a
strictValueForm position =
  errorAt StrictValueForm position $
    fromString "a strict definition at the top of a module must already be a value: a lambda, a function with arguments, a literal of a built-in type, or a constructor; without the ! it is lazy"

strictRecursive :: Position -> a
strictRecursive position =
  errorAt StrictRecursive position $
    fromString "a strict local definition is evaluated where its let or where is entered, so it cannot use itself, directly or through other definitions of the same let or where, the functions it calls among them, even inside their lambdas or arguments; only a strict definition that is itself a lambda or a function with arguments may use itself; without the ! it is lazy"

-- |
-- Something whose scheme names parameters, given some of them and not all.
-- The parameters are given all at once, as what the scheme requires is.
schemeParametersMissing :: Position -> Int -> Int -> a
schemeParametersMissing position given count =
  errorAt SchemeParameters position $
    fromString $
      "this is given "
        ++ show given
        ++ " of the "
        ++ show count
        ++ " parameters its scheme names, which are given all at once, with it, as the arguments it is written with first: they are not curried, so give them all, or write a lambda, as \\x -> f x y, for a function of some of them"

-- |
-- Something whose scheme names parameters, used without them where they
-- are not wanted as they are.
schemeParametersBare :: Position -> Int -> a
schemeParametersBare position count =
  errorAt SchemeParameters position $
    fromString $
      "this is used without the "
        ++ show count
        ++ " parameters its scheme names: it is not a function, but takes them all at once, so give them where it is used, write a lambda that does, as \\x y -> f x y, for a function of them, or give it where a scheme of the same parameters is wanted"

-- |
-- An equation, or a lambda, of a scheme that names parameters, that does
-- not bind all of them.
schemeParametersUnbound :: Position -> Int -> Int -> a
schemeParametersUnbound position bound count =
  errorAt SchemeParameters position $
    fromString $
      "this binds "
        ++ show bound
        ++ " of the "
        ++ show count
        ++ " parameters its scheme names, which are given all at once: bind each of them, by position, before anything else"

-- |
-- Something other than a lambda, a name or a conditional of them where a
-- scheme that names parameters is wanted.
schemeParametersHeld :: Position -> a
schemeParametersHeld position =
  errorAt UnsupportedFeature position $
    fromString "where a scheme that names parameters is wanted, as an argument's or a field's may be, what is given is one function of the evidence and the parameters, so it has to be a lambda of the parameters, a name of something that takes them, or an if of those"

-- |
-- A name of something whose scheme does not name the parameters wanted,
-- given where a scheme that names them is wanted.
schemeParametersTaken :: Position -> Int -> a
schemeParametersTaken position count =
  errorAt SchemeParameters position $
    fromString $
      "this is given where a scheme that names "
        ++ show count
        ++ " parameters is wanted, but its own scheme does not name as many: what is given there takes the parameters all at once, so give a lambda of them, as \\x y -> f x y, or a name of something whose scheme names them"

clausePastForall :: Position -> a
clausePastForall position =
  errorAt ClausePastForall position $
    fromString "this clause binds a parameter past a forall in its function's type, as g n x does for g :: Int -> forall a. a -> a, and it is matched there by itself: were a pattern there not to match, or a guard to be false, the next clause would not be tried, so only the last clause may have patterns there that can fail, or guards; match on them with a case inside one clause instead"

constrainedLevity :: Position -> a
constrainedLevity position =
  errorAt ConstrainedLevity position $
    fromString "a field of a type that requires something, as in forall a. Num a => a, is held as a function of the evidence for it, which is always a value, so it cannot be held at a levity as in ~!s (forall a. Num a => a): leave out the ~!s"

lazyUnboxed :: Position -> a
lazyUnboxed position =
  errorAt LazyUnboxed position $
    fromString "a value of an unboxed type, such as Int# or Double#, is always evaluated, so it cannot be bound lazily: bind it strictly, with ! before its type, as in !Int# -> Int# or x :: !Int#, or, where a function or a case binds it, with a bang pattern, !x"

lazyUnboxedField :: Position -> a
lazyUnboxedField position =
  errorAt LazyUnboxed position $
    fromString "a field of an unboxed type, such as Int# or Double#, holds a value, so it cannot be lazy: write ! before its type"

-- |
-- What a counted name is said to be: a linear name, or a local definition
-- that holds what is linear.
linearly :: Bool -> Builder -> Builder
linearly defined name
  | defined = name <> fromString " is defined with what is linear, so it has to be used exactly once,"
  | otherwise = name <> fromString " is linear, so it has to be used exactly once,"

-- | A linear name that is not used.
linearUnused :: Position -> Bool -> Builder -> a
linearUnused position defined name =
  errorAt NonLinear position $
    linearly defined name <> fromString " but it is never used"

-- | A linear name that is used more than once.
linearUsedMore :: Position -> Bool -> Builder -> a
linearUsedMore position defined name =
  errorAt NonLinear position $
    linearly defined name <> fromString " but it is used more than once"

-- |
-- A linear name used where it may be used more than once: in what is given
-- to a function that is not linear in it, or in something that is.
linearUnder :: Position -> Bool -> Builder -> a
linearUnder position defined name =
  errorAt NonLinear position $
    linearly defined name
      <> fromString
        " but it is used where it may be used more than once: in what is given to a function that is not linear in what it is given, or in a local definition, a guard, a do block or a comprehension, which may be run more than once"

-- | A linear name that one branch uses and another does not.
linearBranches :: Position -> Bool -> Builder -> a
linearBranches position defined name =
  errorAt NonLinear position $
    linearly defined name <> fromString " in each branch, but some branches here use it and others do not"

-- | A pattern of something linear that does not keep all of it.
linearPattern :: Position -> a
linearPattern position =
  errorAt LinearPattern position $
    fromString "what is linear has to be used whole: its pattern may take it apart with constructors and name what it holds, but not leave any of it with _ or out of a record pattern, be lazy with ~, or name it twice with @"

-- | An inline declaration of something that is not a function of the module.
inlineUnknown :: Position -> a
inlineUnknown position =
  errorAt InvalidInline position $
    fromString "only a definition at the top of this module can be declared inline"

-- | An inline function that would be put inside itself.
inlineRecursive :: Position -> a
inlineRecursive position =
  errorAt InvalidInline position $
    fromString "an inline function is put where it is used, so it cannot use itself, or another inline function that uses it"

nestedStrictness :: Position -> a
nestedStrictness position =
  errorAt NestedStrictness position $
    fromString "a strictness cannot be inside another, as in !(!t): give it once"

-- |
-- Parameters named in a signature's context where the extension that
-- allows them is off.
schemeParametersOff :: Position -> a
schemeParametersOff position =
  errorAt UnsupportedFeature position $
    fromString "parameters named in a signature need {-# LANGUAGE SchemeParameters #-}"

strictFunctions = fromString "strict functions"

gadts = fromString "GADTs"

constraintedTypeDefaulting = fromString "constrained type defaulting"

runST = fromString "runST"

unsupportedFeature :: Builder -> Position -> a
unsupportedFeature feature position =
  errorAt UnsupportedFeature position $ fromString "unsupported feature: " <> feature

unsupportedFeatureRunST :: Position -> a
unsupportedFeatureRunST = unsupportedFeature runST

unsupportedFeatureConstraintedTypeDefaulting :: Position -> a
unsupportedFeatureConstraintedTypeDefaulting =
  unsupportedFeature constraintedTypeDefaulting

unsupportedFeatureStrictFunctions :: Position -> a
unsupportedFeatureStrictFunctions =
  unsupportedFeature strictFunctions

unsupportedFeatureGADTs :: Position -> a
unsupportedFeatureGADTs = unsupportedFeature gadts


-- | A foreign function of a type that is not passed to C.
unsupportedForeignType :: Position -> a
unsupportedForeignType =
  unsupportedFeature
    (fromString "a foreign type other than a number, Char, Bool, an address and (), in IO or not, with nothing required of its variables")

-- | A foreign import of an address, or of something not named by a C name.
unsupportedForeignEntity :: Position -> a
unsupportedForeignEntity = unsupportedFeature (fromString "a foreign import of other than a C function by name")

-- | A class whose context says two types are the same. A class has one
-- parameter, and nothing else may be in its context, so this could only
-- say what that parameter is.
superclassEquality :: Position -> a
superclassEquality position =
  errorAt SuperclassEquality position $
    fromString "a class's context cannot say that two types are the same: it could only fix the class's one parameter to one type"
