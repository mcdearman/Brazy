{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A type declaration once its pieces are gathered: one data, GADT, class
-- or synonym declaration, and at most one kind signature. It holds the
-- resolved declaration with its constructors, selectors or methods, which
-- the terms and constructors of the group refer to; a newtype must have
-- exactly one lazy field. Also the type bindings a declaration group
-- makes, with the fixities of type operators.
module Semantic.Resolve.Temporary.Complete.TypeDeclaration where

import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (catMaybes, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Strict.Maybe as Strict (Maybe (..))
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Vector.Strict as Strict.Vector
import Error (duplicateTypeEntries, invalidNewtype, invalidStruct, missingTypeDeclaration)
import qualified Semantic.Resolve.Go.Entry as Entry (unboxed)
import qualified Semantic.Index.Type0 as Type0
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Index.Type3 as Type3
import Semantic.Layout (Normal)
import qualified Semantic.Resolve.Binding.Type as Type (Binding, BindingF (..), Detail (..), Header (..))
import Semantic.Resolve.Temporary.Complete.Constructor (Constructor (Constructor))
import qualified Semantic.Resolve.Temporary.Complete.Constructor as Constructor
import Semantic.Resolve.Temporary.Complete.GADTConstructor (GADTConstructor (GADTConstructor))
import qualified Semantic.Resolve.Temporary.Complete.GADTConstructor as GADTConstructor
import Semantic.Resolve.Temporary.Complete.Method (Method (Method))
import qualified Semantic.Resolve.Temporary.Complete.Method as Method
import Semantic.Resolve.Temporary.Complete.Selector (Selector (Selector))
import qualified Semantic.Resolve.Temporary.Complete.Selector as Selector
import qualified Semantic.Resolve.Temporary.Partial.More.ADT as More (ADT (ADT))
import qualified Semantic.Resolve.Temporary.Partial.More.ADT as More.ADT
import qualified Semantic.Resolve.Temporary.Partial.More.Class as More (Class (Class))
import qualified Semantic.Resolve.Temporary.Partial.More.Class as More.Class
import qualified Semantic.Resolve.Temporary.Partial.More.GADT as More (GADT (GADT))
import qualified Semantic.Resolve.Temporary.Partial.More.GADT as More.GADT
import qualified Semantic.Resolve.Temporary.Partial.More.Synonym as More (Synonym (Synonym))
import qualified Semantic.Resolve.Temporary.Partial.More.Synonym as More.Synonym
import qualified Semantic.Resolve.Temporary.Partial.TypeDeclaration as Partial
import Semantic.Scope (Environment ((:+)), Local)
import Semantic.Stage (Equal (..), Resolve)
import Semantic.Tree.Combinators.Inferred (Inferred (..))
import qualified Semantic.Tree.Constructor as Real.Constructor
import qualified Semantic.Tree.Entry as Real.Entry
import qualified Semantic.Tree.StrictnessAnnotation as StrictnessAnnotation
import qualified Semantic.Tree.Synonym as Real.Synonym
import qualified Semantic.Tree.TypeDeclaration as Real (TypeDeclaration (..), locality)
import qualified Semantic.Tree.TypeDeclarationExtra as Real.Extra
import qualified Semantic.Tree.TypeDefinition as Real (TypeDefinition (..))
import qualified Semantic.Tree.TypeDefinition2 as Real (Annotation (..), TypeDefinition2 (..))
import Syntax.Position (Position)
import qualified Syntax.Tree.Fixity as Associativity (Associativity (..))
import qualified Syntax.Tree.Brand as Brand
import qualified Syntax.Tree.Declaration as Syntax (Declaration (..))
import Syntax.Tree.Fixity (Fixity (..))
import Syntax.Tree.Marked (Marked ((:@)))
import Syntax.Lexer (operatorType, runConstructorSymbol, runVariableSymbol)
import Syntax.Variable (ConstructorIdentifier)
import qualified Syntax.Variable as Variable
import Verbose (Debug (resolving))

data Constructors scope
  = ADT !(Strict.Vector (Constructor (Local ':+ scope)))
  | GADT !(Strict.Vector (GADTConstructor scope))
  | NoConstructors

data Fields scope
  = Methods !(Strict.Vector (Method (Local ':+ scope)))
  | Selectors !(Strict.Vector Selector)
  | NoFields

data TypeDeclaration scope = TypeDeclaration
  { position :: !Position,
    name :: !ConstructorIdentifier,
    fields :: !(Fields scope),
    constructors :: !(Constructors scope),
    declaration :: forall locality. Real.TypeDeclaration locality Identity Normal Resolve scope,
    extra :: Real.Extra.TypeDeclarationExtra Normal Resolve scope
  }

shrink :: TypeDeclaration scope -> Real.TypeDeclaration locality Identity Normal Resolve scope
shrink = declaration

shrinkExtra :: TypeDeclaration scope -> Real.Extra.TypeDeclarationExtra Normal Resolve scope
shrinkExtra = extra

merge :: (Debug verbose) => NonEmpty (Partial.TypeDeclaration scope) -> verbose (TypeDeclaration scope)
merge entries@(entry :| _) =
  let typeDeclaration declaration =
        TypeDeclaration
          { position,
            name,
            fields,
            constructors,
            declaration = Real.locality declaration,
            extra
          }
   in typeDeclaration <$> declaration
  where
    extra
      | Just _ <- adt = Real.Extra.ADT {position}
      | Just _ <- gadt = Real.Extra.GADT {position}
      | Just (position, More.Class {methods}) <- classx =
          Real.Extra.Class
            { position,
              methods = fmap Method.shrinkExtra methods
            }
      | Just _ <- synonym = Real.Extra.Synonym {position}
      | otherwise = seq declaration (error "bad extra")

    declaration = case catMaybes [fmap fst adt, fmap fst gadt, fmap fst classx, fmap fst synonym] of
      [] -> missingTypeDeclaration position
      [_]
        | Just (position, More.ADT {brand, parameters, constructors, selectors}) <- adt,
          constructorNames <- Constructor.name <$> constructors,
          constructors <- fmap Constructor.shrink constructors,
          selectors <- fmap Selector.shrink selectors ->
            let sane
                  | Brand.Newtype <- brand =
                      if length constructors == 1
                        then case Strict.Vector.head constructors of
                          Real.Constructor.Constructor {entries}
                            | length entries == 1,
                              Real.Entry.Entry {strict} <- Strict.Vector.head entries,
                              StrictnessAnnotation.Lazy <- strict ->
                                ()
                          _ -> invalidNewtype position
                        else invalidNewtype position
                  -- A struct has one constructor, each of whose fields is
                  -- an Int# or a Double#, held as a value.
                  | Brand.Struct <- brand =
                      case toList constructors of
                        [Real.Constructor.Constructor {entries}]
                          | all field entries -> ()
                        _ -> invalidStruct position
                  | otherwise = ()
                field Real.Entry.Entry {entry, strict}
                  | StrictnessAnnotation.Strict <- strict = Entry.unboxed entry
                  | otherwise = False
             in Verbose.resolving (Variable.print' name) $ case seq sane annotation of
                  Strict.Nothing ->
                    Real.TypeDeclaration
                      { position,
                        name,
                        constructorNames,
                        definition =
                          Real.Inferred
                            Real.::: Identity
                              Real.ADT
                                { position,
                                  brand,
                                  parameters,
                                  constructors,
                                  selectors
                                },
                        kind = Identity Inferred
                      }
                  Strict.Just annotation ->
                    Real.TypeDeclaration
                      { position,
                        name,
                        constructorNames,
                        definition =
                          Real.Annotated (Identity annotation)
                            Real.::: Identity
                              Real.ADT
                                { position,
                                  brand,
                                  parameters,
                                  constructors,
                                  selectors
                                },
                        kind = Identity Inferred
                      }
        | Just (position, More.GADT {brand = Brand.Struct}) <- gadt -> invalidStruct position
        | Just (_, More.GADT {brand, parameters, gadtConstructors, selectors}) <- gadt,
          constructorNames <- GADTConstructor.name <$> gadtConstructors,
          gadtConstructors <- fmap GADTConstructor.shrink gadtConstructors,
          selectors <- fmap Selector.shrink selectors ->
            Verbose.resolving (Variable.print' name) $
              case annotation of
                Strict.Nothing ->
                  Real.TypeDeclaration
                    { position,
                      name,
                      constructorNames,
                      definition =
                        Real.Inferred
                          Real.::: Identity
                            Real.GADT
                              { position,
                                parameters,
                                brand,
                                gadtConstructors,
                                selectors,
                                unsupported = Refl
                              },
                      kind = Identity Inferred
                    }
                Strict.Just annotation ->
                  Real.TypeDeclaration
                    { position,
                      name,
                      constructorNames,
                      definition =
                        Real.Annotated (Identity annotation)
                          Real.::: Identity
                            Real.GADT
                              { position,
                                parameters,
                                brand,
                                gadtConstructors,
                                selectors,
                                unsupported = Refl
                              },
                      kind = Identity Inferred
                    }
        | Just (position, More.Class {parameter, constraints, methods}) <- classx,
          methods <- fmap Method.shrink methods -> Verbose.resolving (Variable.print' name) $
            case annotation of
              Strict.Nothing ->
                Real.TypeDeclaration
                  { position,
                    name,
                    constructorNames = Strict.Vector.empty,
                    definition =
                      Real.Inferred
                        Real.::: Identity
                          Real.Class
                            { position,
                              parameter,
                              constraints,
                              methods
                            },
                    kind = Identity Inferred
                  }
              Strict.Just annotation ->
                Real.TypeDeclaration
                  { position,
                    name,
                    constructorNames = Strict.Vector.empty,
                    definition =
                      Real.Annotated (Identity annotation)
                        Real.::: Identity
                          Real.Class
                            { position,
                              parameter,
                              constraints,
                              methods
                            },
                    kind = Identity Inferred
                  }
        | Just
            ( _,
              More.Synonym
                { parameters,
                  synonym
                }
              ) <-
            synonym -> Verbose.resolving (Variable.print' name) $ case annotation of
            Strict.Nothing ->
              Real.TypeDeclaration
                { position,
                  name,
                  constructorNames = Strict.Vector.empty,
                  definition =
                    Real.Synonym $
                      Identity $
                        Strict.Nothing
                          Real.Synonym.::: Real.Synonym.SynonymBody
                            { parameters,
                              synonym,
                              kind = Inferred
                            },
                  kind = Identity Inferred
                }
            Strict.Just annotation ->
              Real.TypeDeclaration
                { position,
                  name,
                  constructorNames = Strict.Vector.empty,
                  definition =
                    Real.Synonym $
                      Identity $
                        Strict.Just annotation
                          Real.Synonym.::: Real.Synonym.SynonymBody
                            { parameters,
                              synonym,
                              kind = Inferred
                            },
                  kind = Identity Inferred
                }
      entries -> duplicateTypeEntries entries
    position = Partial.position entry
    name = Partial.name entry
    fields
      | Just (_, More.ADT {selectors}) <- adt = Selectors selectors
      | Just (_, More.GADT {selectors}) <- gadt = Selectors selectors
      | Just (_, More.Class {methods}) <- classx = Methods methods
      | otherwise = NoFields
    constructors
      | Just (_, More.ADT {constructors}) <- adt = ADT constructors
      | Just (_, More.GADT {gadtConstructors}) <- gadt = GADT gadtConstructors
      | otherwise = NoConstructors
    adt = case mapMaybe adt (toList entries) of
      [] -> Nothing
      [adt] -> Just adt
      adts -> duplicateTypeEntries (map fst adts)
      where
        adt = \case
          Partial.ADT
            { position,
              adt
            } -> Just (position, adt)
          _ -> Nothing

    gadt = case mapMaybe gadt (toList entries) of
      [] -> Nothing
      [gadt] -> Just gadt
      gadts -> duplicateTypeEntries (map fst gadts)
      where
        gadt = \case
          Partial.GADT
            { position,
              gadt
            } -> Just (position, gadt)
          _ -> Nothing

    classx = case mapMaybe classx (toList entries) of
      [] -> Nothing
      [classx] -> Just classx
      classes -> duplicateTypeEntries (map fst classes)
      where
        classx = \case
          Partial.Class {position, classx} ->
            Just (position, (classx))
          _ -> Nothing

    synonym = case mapMaybe synonym (toList entries) of
      [] -> Nothing
      [synonym] -> Just synonym
      synonyms -> duplicateTypeEntries (map fst synonyms)
      where
        synonym = \case
          Partial.Synonym {position, synonym} ->
            Just (position, synonym)
          _ -> Nothing

    annotation = case mapMaybe annotation (toList entries) of
      [] -> Strict.Nothing
      [(_, annotation)] -> Strict.Just annotation
      annotations -> duplicateTypeEntries (map fst annotations)
      where
        annotation = \case
          Partial.Annotation {position, annotation} -> Just (position, annotation)
          _ -> Nothing

indexes :: Strict.Vector (TypeDeclaration scope) -> Map ConstructorIdentifier Int
indexes types = Map.fromList $ zip [name typex | typex <- toList types] [0 ..]

-- |
-- How the type operators a module declares bind: as a fixity declaration in
-- the module says of the operator written the same.
operatorFixities :: [Syntax.Declaration Position] -> Map ConstructorIdentifier Fixity
operatorFixities declarations =
  Map.fromList
    [ (operatorType symbol, fixity)
      | Syntax.Infix {fixity, termNames'} <- declarations,
        _ :@ name <- toList termNames',
        Just symbol <- [symbolOf name]
    ]
  where
    symbolOf = \case
      Variable.Variable (Variable.VariableSymbol symbol) -> Just (runVariableSymbol symbol)
      Variable.Constructor (Variable.ConstructorSymbol symbol) -> Just (runConstructorSymbol symbol)
      _ -> Nothing

bindings ::
  Map ConstructorIdentifier Fixity ->
  (Int -> Type0.Index scope) ->
  Strict.Vector (TypeDeclaration scope) ->
  Map ConstructorIdentifier (Type.Binding scope)
bindings fixities index types = Map.mapWithKey typeIndex (indexes types)
  where
    typeIndex typeName vectorIndex =
      Type.Header
        { position,
          constructors =
            case constructors of
              ADT constructors ->
                Set.fromList
                  [name | Constructor {name} <- toList constructors]
              GADT gadtConstructors ->
                Set.fromList
                  [name | GADTConstructor {name} <- toList gadtConstructors]
              NoConstructors -> Set.empty,
          fields =
            case fields of
              Selectors selectors -> Set.fromList [name | Selector {name} <- toList selectors]
              Methods methods -> Set.fromList [name | Method {name} <- toList methods]
              NoFields -> Set.empty
        }
        Type.:@ Identity
          Type.Binding
            { index = Type3.Index $ Type2.Index $ Type0.normal $ index vectorIndex,
              methods =
                case fields of
                  Methods methods -> Map.fromList (zipWith (\(Method {name}) i -> (name, i)) (toList methods) [0 ..])
                  _ -> Map.empty,
              fixity = Map.findWithDefault Fixity {associativity = Associativity.Left, precedence = 9} typeName fixities
            }
      where
        TypeDeclaration {position, fields, constructors} =
          types Strict.Vector.! vectorIndex
