-- |
-- Make a fresh instance of a data type from its Core declaration, to make
-- values of it or to take them apart, with the levity of everything its
-- constructors hold marked as needed when the program runs.
module Semantic.Check.Simple.Data where

import Control.Monad.ST (ST)
import Core.Tree.Constraints (ConstraintsF (Value))
import qualified Core.Tree.Constructor as Core (ConstructorF (..))
import Core.Tree.Data (Data (..), DefinitionF (..))
import Core.Tree.Entry (EntryF (..))
import Core.Tree.Forall (ForallOver (..))
import Core.Tree.Type (Type, TypeF (..))
import qualified Core.Type.Substitute as Type.Substitute
import Data.Foldable (for_, toList)
import qualified Data.Strict.Maybe as Strict (Maybe (..))
import qualified Data.Vector.Strict as Strict.Vector
import Error (mismatchSelectorTypes)
import Semantic.Check.Instanciate.Constructor (ConstructorInstance (..), Use (..))
import {-# SOURCE #-} Semantic.Check.Context (Context)
import Semantic.Check.Instanciate.Data (DataInstance (DataInstance))
import qualified Semantic.Check.Instanciate.Data as DataInstance
import Semantic.Check.Instanciate.Entry (EntryInstance (..))
import qualified Semantic.Check.Simple.Constructor as Constructor
import qualified Semantic.Index.Local as Local
import Semantic.Scope (Environment (..), Local)
import qualified Semantic.Tree.Selector as Selector
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

instanciate :: Use -> Context s scope -> Position -> Data scope -> ST s (DataInstance s scope)
instanciate use _ position Data {parameters, definition = Definition {constructors, selectors, brand}} = do
  types <- traverse (Unify.fresh . Type.Substitute.logical) parameters
  constructors <- traverse (Constructor.instanciate use position brand types) constructors
  let datax =
        DataInstance
          { position,
            types,
            selectors,
            constructors
          }
  pure datax

-- |
-- A type as it is where a value of it is taken apart.
instanciateApart :: Context s scope -> Position -> Data scope -> ST s (DataInstance s scope)
instanciateApart context position datax = do
  datax <- instanciate Match context position datax
  DataInstance.mark context datax
  pure datax

instanciateMark :: Context s scope -> Position -> Data scope -> ST s (DataInstance s scope)
instanciateMark context position datax = do
  datax <- instanciate Build context position datax
  DataInstance.mark context datax
  pure datax

-- |
-- Make the types that the constructors hold a field at the same, where the
-- field is used by its name alone, so that it has to be one type: as a
-- selector, or in a record update. Constructors may hold a field of one
-- name at different types, as in
--
-- > data T a = C {z :: a} | D {z :: Int}
--
-- and the field is then used this way only at the types that make them the
-- same, here for a @T Int@. Where no types do, the use is refused.
agree :: Context s scope -> Position -> Data scope -> DataInstance s scope -> Int -> ST s ()
agree
  context
  position
  Data {definition = Definition {constructors = declared, selectors}}
  DataInstance {constructors}
  selectorIndex = case selectors Strict.Vector.! selectorIndex of
    Selector.Selector {position = declaration, uniform = Selector.Disjoint {indexes, alike = False}} ->
      let held = do
            (constructor, Strict.Just index) <- zip [0 ..] (toList indexes)
            let Core.Constructor {entries = written} = declared Strict.Vector.! constructor
                ConstructorInstance {entries} = constructors Strict.Vector.! constructor
            pure (written Strict.Vector.! index, entries Strict.Vector.! index)
       in case traverse (plain . fst) held of
            Just types
              | unifiable types,
                EntryInstance {entry = first} : rest <- map snd held ->
                  for_ rest $ \EntryInstance {entry} -> Unify.unify context position first entry
            _ -> mismatchSelectorTypes position declaration
    _ -> pure ()
  where
    -- A field with a @forall@ of its own is one type only where it is
    -- written alike in every constructor.
    plain Entry {entry = ForallOver {parameters, constraints = Value {}, result}}
      | null parameters = Just result
    plain _ = Nothing

-- |
-- Whether there are types for the parameters of a data type that make all
-- of these types, which are said in terms of those parameters, the same. A
-- parameter is a variable of the scope just outside the innermost one, which
-- is that of a @forall@ that binds nothing.
unifiable :: [Held scope] -> Bool
unifiable = \case
  [] -> True
  first : rest -> go [] rest
    where
      go _ [] = True
      go solved (typex : types) = case same solved first typex of
        Just solved -> go solved types
        Nothing -> False

-- |
-- Make two types the same, given what is known of the parameters so far,
-- if that can be done.
same :: Known scope -> Held scope -> Held scope -> Maybe (Known scope)
same solved left right = case (known solved left, known solved right) of
  (Variable (Local.Shift (Local.Local index)), Variable (Local.Shift (Local.Local index')))
    | index == index' -> Just solved
  (Variable (Local.Shift (Local.Local index)), typex) -> bind solved index typex
  (typex, Variable (Local.Shift (Local.Local index))) -> bind solved index typex
  (Call function argument, Call function' argument') -> do
    solved <- same solved function function'
    same solved argument argument'
  (Function multiplicity parameter result, Function multiplicity' parameter' result') -> do
    solved <- same solved multiplicity multiplicity'
    solved <- same solved parameter parameter'
    same solved result result'
  (Type universe, Type universe') -> same solved universe universe'
  (Call {}, _) -> Nothing
  (Function {}, _) -> Nothing
  (Type {}, _) -> Nothing
  (left, right)
    | left == right -> Just solved
    | otherwise -> Nothing

-- |
-- A type of what a constructor holds, in terms of the parameters of its
-- data type, and what is known of those parameters: the types some of them
-- have been made to be.
type Held scope = Type (Local ':+ (Local ':+ scope))

type Known scope = [(Int, Held scope)]

-- |
-- A parameter that is known is what it is known to be.
known :: Known scope -> Held scope -> Held scope
known solved = \case
  typex@(Variable (Local.Shift (Local.Local index)))
    | Just typex <- lookup index solved -> known solved typex
    | otherwise -> typex
  typex -> typex

-- |
-- Know a parameter to be a type, unless the type holds it.
bind :: Known scope -> Int -> Held scope -> Maybe (Known scope)
bind solved index typex
  | occurs solved index typex = Nothing
  | otherwise = Just ((index, typex) : solved)

occurs :: Known scope -> Int -> Held scope -> Bool
occurs solved index typex = case known solved typex of
  Variable (Local.Shift (Local.Local index')) -> index == index'
  Call function argument -> occurs solved index function || occurs solved index argument
  Function multiplicity parameter result ->
    occurs solved index multiplicity || occurs solved index parameter || occurs solved index result
  Type universe -> occurs solved index universe
  _ -> False
