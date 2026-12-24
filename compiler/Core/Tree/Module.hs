{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A module in Core: its name, its declarations, and which of its terms are
-- inline functions. A checked module is simplified into one, and the
-- sequent IR is made from these.
module Core.Tree.Module where

import qualified Core.Tree.Declaration as Declaration
import Core.Tree.Declarations (Declarations (..))
import qualified Core.Tree.Declarations as Declarations (simplify)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity)
import Data.Map (Map)
import qualified Data.Map as Map
import Error (inlineUnknown)
import qualified Semantic.Check.Go.Module as Semantic
import Semantic.Layout (Normal)
import Semantic.Scope (Global)
import Semantic.Stage (Check)
import Semantic.Tree.Declaration (Key (Named))
import Syntax.Position (Position)
import Syntax.Variable (FullQualifiers)

data Module = Module
  { name :: !FullQualifiers,
    declarations :: Declarations Global,
    -- | The terms that are inline functions, by their places among the
    -- terms, each with where it was declared inline: see "Core.Inline".
    inlinedTerms :: Map Int Position
  }
  deriving (Show)

simplify :: Semantic.Module Identity Normal Check Global -> Module
simplify Semantic.Module {name, declarations, inlineFunctions} =
  Module
    { name,
      declarations = simplified,
      inlinedTerms = Map.fromList (map place inlineFunctions)
    }
  where
    simplified = Declarations.simplify declarations
    Declarations {terms} = simplified
    places = Map.fromList [(Declaration.name declaration, index) | (index, declaration) <- zip [0 ..] (toList terms)]
    place (position, function) = case Map.lookup (Named function) places of
      Just index -> (index, position)
      Nothing -> inlineUnknown position
