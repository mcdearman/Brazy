{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- The global names of every definition and instance of the modules being
-- compiled, how each is kept, and how the types that hold anything that is
-- not boxed are laid out, worked out before
-- Core is translated into the sequent IR. "Generate.Context" starts from it.
module Generate.Precontext where

import Core.Tree.Declarations (Declarations (..))
import qualified Core.Tree.Declaration as Term (Declaration (..))
import qualified Core.Tree.Module as Core (Module (..))
import qualified Core.Tree.TypeDeclaration as Type (TypeDeclaration (..))
import qualified Core.Tree.Constructor as Constructor (ConstructorF (..), Shape (..))
import qualified Core.Tree.Data as Data (Data (..), DefinitionF (..))
import qualified Core.Tree.Entry as Entry (EntryF (..))
import Core.Representation (Representation (Boxed))
import qualified Core.Representation as Representation (ofLevity)
import Core.Tree.Constraints (ConstraintsF (..))
import Core.Tree.TypeLambda (TypeLambdaOver (..))
import Generate.Layout (Layout (..))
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
import qualified Sequent.Runtime as Runtime (hazy)
import Syntax.Variable (FullyQualifiedConstructorIdentifier ((:.=.)))

data Precontext = Precontext
  { terms :: !(Vector (Vector Global)),
    -- | How each definition is kept.
    kept :: !(Vector (Vector Representation)),
    types :: !(Vector (Vector GlobalType))
  }

-- |
-- What every definition and every instance of some modules is called.
precontext :: Vector Core.Module -> Precontext
precontext modules =
  Precontext
    { terms = names <$> modules,
      kept = holding <$> modules,
      types = instanceNames <$> modules
    }
  where
    -- What the runtime has is not defined by the module that says its types,
    -- and is all functions.
    holding Core.Module {name, declarations = Declarations {terms}}
      | name == Runtime.hazy = Boxed <$ terms
      | otherwise = definitionKept <$> terms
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
              { layout = layout definition,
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
-- How a definition is kept. One that is not boxed is written with a @!@
-- before its type, and its levity says how.
definitionKept :: Term.Declaration scope -> Representation
definitionKept Term.Declaration {definition = TypeLambdaOver {constraints}} = case constraints of
  Value {levity} -> Representation.ofLevity levity
  Constraints {} -> Boxed

-- |
-- How the values of a type are laid out, if any of its constructors holds
-- something that is not boxed, or it is an unboxed struct. Any other type's
-- are laid out as they are written, and nothing has to be asked. A struct
-- that is boxed is laid out as data is.
layout :: TypeDefinition scope -> Maybe Layout
layout = \case
  TypeDefinition.Data Data.Data {definition = Data.Definition {brand, constructors}}
    | struct || any (any (/= Boxed)) held -> Just Layout {struct, held}
    where
      struct = case brand of
        Brand.UnboxedStruct -> True
        _ -> False
      held = map holding (toList constructors)
  _ -> Nothing
  where
    -- After its fields, a value holds the evidence for what its constructor
    -- requires of its types.
    holding Constructor.Constructor {entries, shape} =
      [representation | Entry.Entry {representation} <- toList entries] ++ case shape of
        Constructor.Indexed {asked} -> map (const Boxed) (toList asked)
        Constructor.Ordinary -> []
