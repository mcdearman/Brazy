{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Parser syntax tree for declaration groups
module Syntax.Tree.Declarations where

import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Vector.Strict as Strict.Vector
import Syntax.FreeVariables (TermBindingVariables (..))
import Syntax.Parser
  ( Parser,
    betweenBraces,
    sepEndBySemicolon,
  )
import Syntax.Position (Position)
import Data.Foldable (toList)
import qualified Data.Map as Map
import Syntax.Tree.Marked (Marked ((:@)))
import Syntax.Tree.Declaration (Declaration)
import qualified Syntax.Tree.Declaration as Declaration

newtype Declarations position
  = -- |
    -- > let { x = e ; y = e } in e
    -- >     ^^^^^^^^^^^^^^^^^
    Declarations {declarations :: Strict.Vector (Declaration position)}
  deriving (Show)

instance TermBindingVariables Declarations where
  termBindingVariables Declarations {declarations} = foldMap termBindingVariables declarations

parse :: Parser (Declarations Position)
parse =
  declarations . named . Strict.Vector.fromList . concatMap withDerived
    <$> betweenBraces (sepEndBySemicolon Declaration.parse)
  where
    declarations declarations = Declarations {declarations}
    named declarations = fmap (Declaration.parameterised parameterised) declarations
      where
        parameterised =
          Map.fromList
            [ (name, parameterNames)
              | Declaration.Annotation {termNames, parameterNames} <- toList declarations,
                not (null parameterNames),
                _ :@ name <- toList termNames
            ]
    -- A declaration, and then the instances it asks to be derived.
    withDerived declaration = declaration : Declaration.derived declaration

empty = Declarations {declarations = Strict.Vector.empty}
