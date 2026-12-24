-- |
-- Put inline functions where they are used.
--
-- A function declared @inline f@, where the @InlineFunctions@ extension is
-- on, is not a definition of the program that runs. Every use of it, in
-- any module, is replaced with what it is defined as, given the types and
-- the evidence the use is given, and the definition itself is left out of
-- what is compiled (see 'Sequent.FromCore.moduleDefinitions'). A use that
-- gives it every argument is then a call of a function that is written
-- where it is called, which the sequent calculus works out at once; one
-- that gives it fewer, or none, is that function where it is used.
--
-- An inline function may use other inline functions, which are put in it
-- first. One that would be put inside itself, by using itself or another
-- that uses it, is refused: it could never be put anywhere whole.
module Core.Inline (expand) where

import Core.Substitute (Category (Inline))
import qualified Core.Substitute as Substitute
import Core.Tree.Declaration (Declaration (..))
import Core.Tree.Declarations (Declarations (..))
import Core.Tree.Expression (Expression)
import qualified Core.Tree.Module as Core (Module (..))
import Core.Tree.TypeLambda (TypeLambdaOver (..))
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Strict.Maybe as Strict (Maybe (..))
import Data.Vector (Vector)
import qualified Data.Vector as Vector
import Error (inlineRecursive)
import Semantic.Scope (Environment (..), Global, Local)
import Syntax.Position (Position)

expand :: Vector Core.Module -> Vector Core.Module
expand modules
  | all (\Core.Module {inlinedTerms} -> Map.null inlinedTerms) modules = modules
  | otherwise = Vector.map rewrite modules
  where
    -- Each module's own inline functions are put in themselves first, so
    -- that one that uses itself is refused even where it is not used.
    rewrite modulex@Core.Module {declarations, inlinedTerms} =
      foldr seq () [found [] global local | (global, local) <- Map.keys inline, local `Map.member` inlinedTerms, owned global]
        `seq` modulex {Core.declarations = Substitute.map (Inline (found [])) declarations}
      where
        owned global = case modules Vector.! global of
          Core.Module {name} -> name == Core.name modulex
    -- The inline functions, each with where it was declared inline.
    inline :: Map (Int, Int) Position
    inline =
      Map.fromList
        [ ((global, local), position)
        | (global, Core.Module {inlinedTerms}) <- zip [0 ..] (Vector.toList modules),
          (local, position) <- Map.toList inlinedTerms
        ]
    -- What an inline function is, with the inline functions it uses put
    -- in it, from inside the ones that are being put in already.
    found :: [(Int, Int)] -> Int -> Int -> Strict.Maybe (Expression (Local ':+ Global))
    found inside global local = case Map.lookup (global, local) inline of
      Nothing -> Strict.Nothing
      Just position
        | (global, local) `elem` inside -> inlineRecursive position
        | otherwise -> Strict.Just (Substitute.map (Substitute.over (Inline (found ((global, local) : inside)))) result)
        where
          Core.Module {declarations = Declarations {terms}} = modules Vector.! global
          Declaration {definition = TypeLambdaOver {result}} = terms Vector.! local
