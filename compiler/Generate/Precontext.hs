{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- The global names of every definition and instance of the modules being
-- compiled, and which constructor fields are strict, worked out before
-- Core is translated into the sequent IR. "Generate.Context" starts from it.
module Generate.Precontext where

import Core.Tree.Declarations (Declarations (..))
import qualified Core.Tree.Declaration as Term (Declaration (..))
import qualified Core.Tree.Module as Core (Module (..))
import qualified Core.Tree.TypeDeclaration as Type (TypeDeclaration (..))
import qualified Core.Tree.Constructor as Constructor (ConstructorF (..))
import qualified Core.Tree.Data as Data (Data (..), DefinitionF (..))
import qualified Core.Tree.Entry as Entry (EntryF (..))
import Core.Representation (Representation (RawDouble, RawInt))
import Core.Tree.TypeDefinition (TypeDefinition)
import qualified Core.Tree.TypeDefinition as TypeDefinition (TypeDefinition (..))
import Data.Foldable (toList)
import qualified Syntax.Tree.Brand as Brand
import qualified Data.Map as Map
import Data.Text (Text)
import Data.Vector (Vector)
import qualified Data.Vector as Vector
import Generate.Global (Global (Global))
import qualified Generate.Global as Global
import Generate.GlobalType (GlobalType (GlobalType))
import qualified Generate.GlobalType as GlobalType
import qualified Generate.Mangle as Mangle
import qualified Semantic.Index.Type as Type (Index (..))
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Scope as Scope
import Syntax.Variable (FullyQualifiedConstructorIdentifier ((:.=.)))

data Precontext = Precontext
  { terms :: !(Vector (Vector Global)),
    types :: !(Vector (Vector GlobalType))
  }

-- |
-- What every definition and every instance of some modules is called.
precontext :: Vector Core.Module -> Precontext
precontext modules =
  Precontext
    { terms = names <$> modules,
      types = instanceNames <$> modules
    }
  where
    names Core.Module {name = path, declarations = Declarations {terms}} = generate <$> terms
      where
        generate Term.Declaration {name} =
          Global
            { path,
              name = Mangle.mangle name
            }
    instanceNames
      Core.Module
        { name = path,
          declarations = Declarations {types, classInstances, dataInstances}
        } = Vector.zipWith3 generate types classInstances dataInstances
        where
          global name = Global {path, name}
          generate Type.TypeDeclaration {name, definition} classInstances dataInstances =
            GlobalType
              { struct = layout definition,
                classInstances =
                  let go key _ = global $ single Mangle.Class key
                   in Map.mapWithKey go classInstances,
                dataInstances =
                  let go key _ = global $ single Mangle.Data key
                   in Map.mapWithKey go dataInstances
              }
            where
              single :: Mangle.Brand -> Type2.Index Scope.Global -> Text
              single brand = Mangle.mangleInstance target brand name
              target :: Type.Index Scope.Global -> FullyQualifiedConstructorIdentifier
              target (Type.Global global local) = targetPath :.=. targetName
                where
                  Core.Module
                    { name = targetPath,
                      declarations = Declarations {types}
                    } = modules Vector.! global
                  Type.TypeDeclaration {name = targetName} = types Vector.! local

-- |
-- How a struct is laid out: whether each field is a @Double#@, held as its
-- bits, or else an @Int#@, held as its word. One that holds anything else is
-- laid out as data is.
layout :: TypeDefinition scope -> Maybe [Bool]
layout = \case
  TypeDefinition.Data
    Data.Data
      { definition =
          Data.Definition
            { brand = Brand.Struct,
              constructors
            }
      }
      | [Constructor.Constructor {entries}] <- toList constructors ->
          traverse (\Entry.Entry {representation} -> raw representation) (toList entries)
  _ -> Nothing
  where
    raw = \case
      RawDouble -> Just True
      RawInt -> Just False
      _ -> Nothing
