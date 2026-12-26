{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- Resolves all the modules of a program together: what each imports and
-- exports is worked out from the declarations of all of them, and each
-- module's declarations are resolved in the scope that results. Two
-- modules of one name are an error. Also reads a module's @default@
-- declaration, which may list only builtin types of numbers.
module Semantic.Resolve.Temporary.Complete.Module where

import Control.Monad.Fix (mfix)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Vector (Vector)
import qualified Data.Vector as Vector
import Error (Position, duplicateModuleEntries, inlineUnknown, unsupportedFeatureConstraintedTypeDefaulting)
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Index.Type3 as Type3
import qualified Semantic.Index.Term as Term
import qualified Semantic.Index.Term0 as Term0 (Index (..))
import qualified Semantic.Index.Type0 as Type0
import Semantic.Layout (Normal)
import Semantic.Resolve.Bindings (Bindings)
import qualified Semantic.Resolve.Bindings as Bindings
import Semantic.Resolve.Canonical (Canonical)
import Semantic.Resolve.Context (Context (..), (!=.*), (</>))
import qualified Semantic.Resolve.Context as Context
import Semantic.Resolve.Core (CoreF (Core))
import qualified Semantic.Resolve.Core as Core
import Semantic.Resolve.Import (pickImports, pickPrelude)
import qualified Semantic.Resolve.Import as Import
import Semantic.Resolve.Stability (Stability (..))
import Semantic.Resolve.Temporary.Complete.Declarations (Declarations)
import qualified Semantic.Resolve.Temporary.Complete.Declarations as Declarations
import Semantic.Scope (Global)
import Semantic.Stage (Resolve)
import qualified Semantic.Tree.Module as Real
import Syntax.Extensions (Extensions (..))
import Syntax.FreeVariables (termBindingVariables)
import qualified Syntax.Tree.Declaration as Syntax (Declaration (..), toImport)
import qualified Syntax.Tree.Declarations as Syntax (Declarations (..))
import qualified Syntax.Tree.Module as Syntax (Module (..), declarations, name)
import Syntax.Variable (FullQualifiers)
import Syntax.Tree.Marked (Marked ((:@)))
import qualified Syntax.Variable as Variable
import Verbose (Debug (creatingIndexes))

data Module = Module
  { name :: !FullQualifiers,
    declarations :: Declarations Global,
    defaulting :: Maybe (Position, [Type2.Index Global]),
    generalisesConstraints :: !Bool,
    -- | Whether linear names are counted, where @LinearTypes@ is on: see
    -- "Semantic.Check.Linear".
    countsLinearity :: !Bool,
    inlineFunctions :: [(Position, Variable.Variable)]
  }

resolve :: forall verbose. (Debug verbose) => Vector (Syntax.Module Position) -> verbose (Vector Module)
resolve modules = mfix $ \main ->
  let bindings :: Vector (Bindings () Global)
      bindings = Vector.imap bound main
        where
          bound index = Declarations.bindings (Term0.Global index) (Type0.Global index) . declarations

      canonical :: Canonical Global
      canonical = Import.pickModules (fmap context indexes)
        where
          context index =
            Import.Module
              { modulePosition,
                extensions,
                imports,
                exports,
                base = bindings Vector.! index
              }
            where
              Syntax.Module
                { modulePosition,
                  extensions,
                  exports,
                  declarations = Syntax.Declarations {declarations}
                } =
                  modules Vector.! index
              imports = mapMaybe Syntax.toImport (toList declarations)
      resolve :: Int -> Syntax.Module Position -> verbose Module
      resolve
        index
        Syntax.Module
          { extensions,
            modulePosition,
            name,
            declarations = ~Syntax.Declarations {declarations}
          } = make <$> resolved
          where
            imports = mapMaybe Syntax.toImport (toList declarations)
            make declarations =
              Module
                { name,
                  declarations = foldr (seq . defined) () inlineFunctions `seq` declarations,
                  defaulting,
                  generalisesConstraints = constrainedGeneralisation extensions,
                  countsLinearity = linearTypes extensions,
                  inlineFunctions
                }
            -- The functions the module declares inline, which have to be
            -- defined at the top of the module.
            inlineFunctions =
              [ (position, function)
              | Syntax.Inline {inlineNames} <- toList declarations,
                position :@ function <- toList inlineNames
              ]
            definitions =
              Set.fromList
                [ function
                | Syntax.Definition {leftHandSide} <- toList declarations,
                  _ :@ function <- termBindingVariables leftHandSide
                ]
            defined (position, function)
              | Set.member function definitions = ()
              | otherwise = inlineUnknown position
            -- What the module's default declaration lists, by the types
            -- that are in scope there. A module has one at most.
            defaulting = case [declaration | declaration@Syntax.Default {} <- toList declarations] of
              [] -> Nothing
              Syntax.Default {startPosition, defaultTypes} : more
                | null more ->
                    Just
                      ( startPosition,
                        [ Type3.toType2 (unsupportedFeatureConstraintedTypeDefaulting startPosition) (context !=.* typeName)
                        | typeName <- toList defaultTypes
                        ]
                      )
                | otherwise -> unsupportedFeatureConstraintedTypeDefaulting startPosition
              _ -> Nothing
            resolved :: verbose (Declarations Global)
            resolved =
              creatingIndexes (Variable.print' name) $
                Declarations.resolve context extensions (Term.Global index) (toList declarations)
            context :: Context Global
            context
              | imports <- pickImports extensions (toList imports) canonical =
                  shadow </> (prelude <> imports) </> (Context.empty extensions) {Context.canonical}
            Extensions {implicitPrelude} = extensions
            prelude
              | implicitPrelude = pickPrelude modulePosition (toList imports) canonical
              | otherwise = Core {globals = Map.empty, locals = mempty}
            binding = Bindings.updateStability (Stable [modulePosition]) $ bindings Vector.! index
            shadow =
              Core
                { globals = Map.singleton name binding,
                  locals = binding
                }
   in sequence $ Vector.imap resolve modules
  where
    names = Vector.map Syntax.name modules
    indexes :: Map FullQualifiers Int
    indexes = Map.fromListWith duplicate $ zip (toList names) [0 ..]
      where
        duplicate left right
          | Syntax.Module {modulePosition = left} <- modules Vector.! left,
            Syntax.Module {modulePosition = right} <- modules Vector.! right =
              duplicateModuleEntries [left, right]

-- |
-- A type a default declaration can list: a builtin type of numbers.
shrink :: Module -> Real.Module Identity Normal Resolve Global
shrink Module {name, declarations, defaulting, generalisesConstraints, countsLinearity, inlineFunctions} =
  Real.Module
    { name,
      generalisesConstraints,
      countsLinearity,
      inlineFunctions,
      declarations = Declarations.shrink declarations,
      defaultDeclaration = defaulting
    }
