{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- One piece of what a declaration group says of a type, read from a single
-- declaration: a data, GADT, class or synonym declaration, or a kind
-- signature. A data declaration has its constructors and record selectors
-- worked out here, and a class its methods.
module Semantic.Resolve.Temporary.Partial.TypeDeclaration where

import Data.Foldable (toList)
import Data.List (find)
import qualified Data.Strict.Maybe as Strict
import qualified Data.Vector.Strict as Strict.Vector
import Error (duplicateConstructorEntries)
import Order (orderList', orderNonEmpty', orderWith')
import Semantic.Resolve.Context (Context (..), augmentLocalTypes)
import qualified Semantic.Resolve.Go.Constraint as Constraint
import qualified Semantic.Resolve.Go.Type as Type (resolve)
import qualified Semantic.Resolve.Go.TypePattern as TypePattern
import Semantic.Resolve.Temporary.Complete.Constructor (Constructor (Constructor))
import qualified Semantic.Resolve.Temporary.Complete.Constructor as Constructor
import qualified Semantic.Resolve.Temporary.Complete.Field as Complete (Field (Field))
import qualified Semantic.Resolve.Temporary.Complete.Field as Complete.Field
import qualified Semantic.Resolve.Temporary.Complete.GADTConstructor as GADTConstructor
import qualified Semantic.Resolve.Temporary.Complete.Method as Method (merge)
import qualified Semantic.Resolve.Temporary.Complete.Selector as Complete (Selector (Selector))
import qualified Semantic.Resolve.Temporary.Complete.Selector as Complete.Selector
import qualified Semantic.Resolve.Temporary.Partial.Method as Method (resolve)
import qualified Semantic.Resolve.Temporary.Partial.More.ADT as More (ADT (ADT))
import qualified Semantic.Resolve.Temporary.Partial.More.ADT as More.ADT
import qualified Semantic.Resolve.Temporary.Partial.More.Class as More (Class (Class))
import qualified Semantic.Resolve.Temporary.Partial.More.Class as More.Class
import qualified Semantic.Resolve.Temporary.Partial.More.GADT as More (GADT (GADT))
import qualified Semantic.Resolve.Temporary.Partial.More.GADT as More.GADT
import qualified Semantic.Resolve.Temporary.Partial.More.Synonym as More (Synonym (Synonym))
import qualified Semantic.Resolve.Temporary.Partial.More.Synonym as More.Synonym
import Semantic.Stage (Resolve)
import qualified Semantic.Tree.Entry as Entry
import qualified Semantic.Tree.Selector as Selector
import qualified Semantic.Tree.StrictnessAnnotation as StrictnessAnnotation
import Semantic.Tree.Type (Type)
import Syntax.Position (Position)
import Syntax.Tree.Brand (Brand (Boxed, Newtype))
import qualified Syntax.Tree.ClassDeclarations as Syntax (ClassDeclarations (..))
import qualified Syntax.Tree.Constructor as Syntax.Constructor (held)
import qualified Syntax.Tree.Data as Syntax (Data (..))
import qualified Syntax.Tree.Declaration as Syntax (Declaration (..))
import qualified Syntax.Tree.Entry as Syntax.Entry (boxing)
import Syntax.Tree.Marked (Marked (..))
import Syntax.Variable (ConstructorIdentifier)

data TypeDeclaration scope
  = ADT
      { position :: !Position,
        name :: !ConstructorIdentifier,
        adt :: !(More.ADT scope)
      }
  | GADT
      { position :: !Position,
        name :: !ConstructorIdentifier,
        gadt :: !(More.GADT scope)
      }
  | Class
      { position :: !Position,
        name :: !ConstructorIdentifier,
        classx :: !(More.Class scope)
      }
  | Synonym
      { position :: !Position,
        name :: !ConstructorIdentifier,
        synonym :: !(More.Synonym scope)
      }
  | Annotation
      { position :: !Position,
        name :: !ConstructorIdentifier,
        annotation :: Type Position Resolve scope
      }

resolve ::
  Context scope ->
  Syntax.Declaration Position ->
  [(ConstructorIdentifier, TypeDeclaration scope)]
resolve context entry = case entry of
  Syntax.Synonym
    { startPosition,
      typeName = name,
      parameters,
      typeDefinition
    }
      | parameters <- TypePattern.resolve context <$> parameters ->
          let item =
                Synonym
                  { position = startPosition,
                    name = name,
                    synonym =
                      More.Synonym
                        { parameters,
                          synonym
                        }
                  }
              synonym = Type.resolve context' typeDefinition
                where
                  context' = augmentLocalTypes parameters context
           in [(name, item)]
  Syntax.Data
    { brand = written,
      startPosition,
      typeName = name,
      parameters,
      dataDefinition
    }
      | parameters <- TypePattern.resolve context <$> parameters,
        -- A newtype's field is held as it is. One written to be held in a
        -- thunk, or with a levity of its own, makes the newtype a type of
        -- its own around what it holds: a data type of one constructor
        -- with one field.
        brand <- case (written, dataDefinition) of
          (Newtype, Syntax.ADT {constructors})
            | [constructor] <- toList constructors,
              [entry] <- Syntax.Constructor.held constructor,
              Syntax.Entry.boxing entry ->
                Boxed
          _ -> written ->
          let item = case dataDefinition of
                Syntax.ADT {constructors = constructorsx} ->
                  ADT
                    { position = startPosition,
                      name,
                      adt =
                        More.ADT
                          { brand,
                            parameters,
                            constructors,
                            selectors
                          }
                    }
                  where
                    context' = augmentLocalTypes parameters context
                    constructors = orderList' duplicate $ map entries $ toList constructorsx
                      where
                        duplicate [constructor] = constructor
                        duplicate constructors =
                          duplicateConstructorEntries
                            [position | Constructor {position} <- constructors]
                        entries constructor = (name, entry)
                          where
                            entry@Constructor {name} =
                              Constructor.resolve context' resolve constructor
                              where
                                resolve = fmap Complete.Selector.name selectors
                    selectors = orderWith' const $ foldMap entries (zip [0 ..] $ toList constructors)
                      where
                        entries (first, Constructor {fields}) = do
                          (index, Complete.Field {name, position, field}) <-
                            zip [0 ..] $ toList fields
                          let fields = Strict.Vector.fromList $ do
                                Constructor {fields} <- toList constructors
                                let check (_, Complete.Field {name = name'}) =
                                      name == name'
                                    found = find check $ zip [0 ..] $ toList fields
                                pure $ case found of
                                  Nothing -> Strict.Nothing
                                  Just (index, Complete.Field {field}) ->
                                    Strict.Just (index, field)
                              strictness = StrictnessAnnotation.anonymize . Entry.strict
                              strict = strictness field
                              indexes = fmap fst <$> fields
                              stricts = fmap (strictness . snd) <$> fields
                              typex = Entry.anonymize $ field
                              types = fmap (Entry.anonymize . snd) <$> fields
                              -- Constructors may hold a field of one name at
                              -- different types. It is built and matched by
                              -- that name as each constructor holds it, and
                              -- it is taken out or updated by the name alone
                              -- only where its types can be made the same,
                              -- which is found where that is done.
                              alike = all (== typex) [typex | Strict.Just typex <- toList types]
                              uniform
                                | Newtype <- brand = False
                                | otherwise =
                                    all (== Strict.Just index) indexes
                                      && all (== Strict.Just strict) stricts
                                      && alike
                          let item =
                                Complete.Selector
                                  { position,
                                    name,
                                    real =
                                      Selector.Selector
                                        { name,
                                          position,
                                          first,
                                          index,
                                          uniform =
                                            if uniform
                                              then
                                                Selector.Uniform {}
                                              else
                                                Selector.Disjoint {indexes, alike}
                                        }
                                  }
                          pure (name, item)
                Syntax.GADT {gadtConstructors = constructors} ->
                  GADT
                    { position = startPosition,
                      name = name,
                      gadt =
                        More.GADT
                          { brand,
                            parameters,
                            gadtConstructors,
                            selectors
                          }
                    }
                  where
                    -- A name that constructors hold something under selects
                    -- it from each of them. Nothing is checked here of the
                    -- types of what is selected: each constructor says its
                    -- own, in variables of its own, and the field is taken
                    -- as the first constructor that has it holds it.
                    selectors = orderWith' const $ foldMap entries (zip [0 ..] $ toList gadtConstructors)
                      where
                        entries (first, constructor) = do
                          (index, GADTConstructor.Field {field = name, at = position, strict}) <-
                            zip [0 ..] $ toList $ GADTConstructor.fields constructor
                          let places = Strict.Vector.fromList $ do
                                constructor <- toList gadtConstructors
                                let check (_, GADTConstructor.Field {field = name'}) = name == name'
                                    found = find check $ zip [0 ..] $ toList $ GADTConstructor.fields constructor
                                pure $ case found of
                                  Nothing -> Strict.Nothing
                                  Just (index, GADTConstructor.Field {strict}) -> Strict.Just (index, strict)
                              uniform
                                | Newtype <- brand = False
                                | otherwise = all (== Strict.Just (index, strict)) places
                              item =
                                Complete.Selector
                                  { position,
                                    name,
                                    real =
                                      Selector.Selector
                                        { name,
                                          position,
                                          first,
                                          index,
                                          uniform =
                                            if uniform
                                              then Selector.Uniform {}
                                              else Selector.Disjoint {indexes = fmap fst <$> places, alike = True}
                                        }
                                  }
                          pure (name, item)
                    gadtConstructors = orderList' duplicate $ (=<<) entries $ toList constructors
                      where
                        duplicate [constructor] = constructor
                        duplicate constructors =
                          duplicateConstructorEntries
                            [GADTConstructor.position constructor | constructor <- constructors]
                        entries constructor = [(GADTConstructor.name entry, entry) | entry <- entries]
                          where
                            entries = GADTConstructor.resolve context names constructor
                            names = fmap Complete.Selector.name selectors
           in [(name, item)]
  Syntax.Class
    { startPosition,
      typeName = name,
      parameter,
      superClasses,
      classDefinition
    }
      | parameter <- TypePattern.resolve context parameter ->
          let Syntax.ClassDeclarations {declarations} = classDefinition
              item =
                Class
                  { position = startPosition,
                    name,
                    classx =
                      More.Class
                        { parameter,
                          constraints,
                          methods
                        }
                  }
              context' = augmentLocalTypes (Strict.Vector.singleton parameter) context
              methods = orderNonEmpty' Method.merge $ foldMap (Method.resolve context') declarations
              constraints = Constraint.resolve context' <$> superClasses
           in [(name, item)]
  Syntax.KindAnnotation {typeNames, kindAnnotation} -> do
    position :@ name <- toList typeNames
    let annotation = Type.resolve context kindAnnotation
    pure (name, Annotation {position, name, annotation})
  _ -> []
