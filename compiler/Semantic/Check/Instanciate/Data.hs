{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A data type made fresh for checking: the types it is given, which are
-- yet to be found, with its constructors and selectors in terms of them.
-- From it come the types of its constructors and selectors and what is
-- known of a selector or a record update.
module Semantic.Check.Instanciate.Data where

import Control.Monad.ST (ST)
import qualified Core.Representation as Representation (Representation (..))
import Core.Tree.Type ((#), (-#>))
import qualified Core.Tree.Type as Core
import qualified Core.Tree.Forall as Forall (strictFunction)
import Data.Foldable (toList, traverse_)
import qualified Data.Strict.Maybe as Strict (Maybe (..))
import qualified Data.Vector.Strict as Strict (Vector)
import qualified Data.Vector.Strict as Strict.Vector
import Order (orderListInt')
import Semantic.Check.Instanciate.Constructor (ConstructorInstance (..))
import qualified Semantic.Check.Instanciate.Constructor as ConstructorInstance
import {-# SOURCE #-} Semantic.Check.Context (Context)
import Semantic.Check.Instanciate.Entry (EntryInstance (..))
import qualified Semantic.Check.Instanciate.Entry as EntryInstance (kept, representation)
import Semantic.Check.Temporary.SelectorInfo (Select (..), SelectorInfo (..))
import qualified Semantic.Check.Temporary.SelectorInfo as SelectorInfo
import Semantic.Check.Temporary.UpdateInfo (UpdateInfo (..))
import qualified Semantic.Check.Temporary.UpdateInfo as UpdateInfo
import qualified Semantic.Index.Constructor as Constructor (Index (..))
import qualified Semantic.Index.Selector as Selector (Index (..))
import qualified Semantic.Index.Type2 as Type2
import Semantic.Tree.Selector (Selector (..))
import qualified Semantic.Tree.Selector as Selector (Uniform (..))
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)
import qualified Syntax.Tree.Brand as Brand

data DataInstance s scope = DataInstance
  { position :: !Position,
    types :: !(Strict.Vector (Unify.Type s scope)),
    constructors :: !(Strict.Vector (ConstructorInstance s scope)),
    selectors :: !(Strict.Vector Selector)
  }

baseType :: DataInstance s scope -> Type2.Index scope -> Unify.Type s scope
baseType DataInstance {types} typeIndex = foldl (#) (Core.constructor typeIndex) types

constructorFunction :: DataInstance s scope -> Constructor.Index scope -> Unify.Type s scope
constructorFunction DataInstance {constructors} Constructor.Index {typeIndex, constructorIndex} =
  ConstructorInstance.kind constructor (constructed constructor typeIndex)
  where
    constructor = constructors Strict.Vector.! constructorIndex

-- |
-- What the type is given.
given :: DataInstance s scope -> Strict.Vector (Unify.Type s scope)
given DataInstance {types} = types

-- |
-- The type a constructor makes a value of.
constructed :: ConstructorInstance s scope -> Type2.Index scope -> Unify.Type s scope
constructed ConstructorInstance {result} typeIndex = foldl (#) (Core.constructor typeIndex) result

selectorFunction :: DataInstance s scope -> Selector.Index scope -> Unify.Type s scope
selectorFunction instancex Selector.Index {typeIndex, selectorIndex} =
  selecting instancex typeIndex selectorIndex (selectorType instancex selectorIndex)

-- |
-- The type of a selector that gives something of a type. An unboxed struct
-- is always evaluated, so its selectors are given it that way. A struct that
-- is boxed is selected from as data is.
selecting :: DataInstance s scope -> Type2.Index scope -> Int -> Unify.Type s scope -> Unify.Type s scope
selecting instancex@DataInstance {constructors} typeIndex selectorIndex result = case brand of
  Brand.UnboxedStruct -> Forall.strictFunction Core.many (selected instancex typeIndex selectorIndex) result
  _ -> selected instancex typeIndex selectorIndex -#> result
  where
    ConstructorInstance {brand} = Strict.Vector.head constructors

-- |
-- The type of what a selector selects from. It is what the first
-- constructor that holds the thing makes: for a constructor that says what
-- type it makes, that type is what the type of what it holds is said in
-- terms of.
selected :: DataInstance s scope -> Type2.Index scope -> Int -> Unify.Type s scope
selected DataInstance {constructors, selectors} typeIndex selectorIndex =
  constructed (constructors Strict.Vector.! first) typeIndex
  where
    Selector {first} = selectors Strict.Vector.! selectorIndex

selectorType :: DataInstance s scope -> Int -> Unify.Type s scope
selectorType instancex selectorIndex = entry
  where
    EntryInstance {entry} = selectorEntry instancex selectorIndex

-- |
-- What a selector selects, as its first constructor holds it.
selectorEntry :: DataInstance s scope -> Int -> EntryInstance s scope
selectorEntry DataInstance {constructors, selectors} selectorIndex = entries Strict.Vector.! index
  where
    Selector {first, index} = selectors Strict.Vector.! selectorIndex
    ConstructorInstance {entries} = constructors Strict.Vector.! first

selectorInfo :: DataInstance s scope -> Int -> SelectorInfo s scope
-- A constructor holds its fields and then the evidence for what it
-- requires, so that is how many things it holds.
selectorInfo DataInstance {position, constructors, selectors} index = case brand of
  Brand.Newtype -> SelectorInfo.Newtype
  -- A struct is selected from as data is, as far as checking goes.
  _ -> case selector of
    Selector {first, index, uniform = Selector.Uniform} -> 
      Uniform
        { position,
          levity = EntryInstance.kept (entries Strict.Vector.! index),
          whole = case brand of
            Brand.UnboxedStruct -> Representation.Fields (EntryInstance.representation <$> toList entries)
            _ -> Representation.Boxed
        }
      where
        ConstructorInstance {entries} = constructors Strict.Vector.! first
    Selector {uniform = Selector.Disjoint {indexes}} ->
      Disjoint
        { position,
          select = Strict.Vector.imap pick indexes
        }
      where
        pick index = \case
          Strict.Just select -> case constructors Strict.Vector.! index of
            constructor@ConstructorInstance {entries} ->
              Select
                { entryCount = length (holding constructor),
                  specificLevity = EntryInstance.kept (entries Strict.Vector.! select),
                  selection = select
                }
          Strict.Nothing -> Bottom {entryCount = length (holding (constructors Strict.Vector.! index))}
  where
    selector@Selector {first} = selectors Strict.Vector.! index
    ConstructorInstance {brand} = constructors Strict.Vector.! first

-- |
-- The levity of each thing a value of a constructor holds: its fields, and
-- then the evidence for what it requires, which is held lazily.
holding :: ConstructorInstance s scope -> Strict.Vector (Unify.Type s scope)
holding constructor@ConstructorInstance {asked} =
  ConstructorInstance.levities constructor <> Strict.Vector.fromList [Core.constructor Type2.Lazy | _ <- asked]

updateInfo :: DataInstance s scope -> UpdateInfo s scope
updateInfo DataInstance {position, constructors, selectors} = case brand of
  Brand.Newtype -> UpdateInfo.Newtype
  _ ->
    Updates
      { position,
        updates = Strict.Vector.imap update constructors
      }
  where
    ConstructorInstance {brand} = Strict.Vector.head constructors
    update :: Int -> ConstructorInstance s scope -> UpdateInfo.Update s scope
    update constructorIndex constructor@ConstructorInstance {entries, asked} =
      UpdateInfo.Update
        { levities = holding constructor,
          selectorIndexes =
            -- Where each selector's field is in this constructor, with which
            -- selector it is. A field need not be in the same place in every
            -- constructor that has it.
            let selections = do
                  (selector, Selector {index, uniform}) <- zip [0 :: Int ..] (toList selectors)
                  case uniform of
                    Selector.Uniform -> [(index, selector)]
                    Selector.Disjoint {indexes} ->
                      case indexes Strict.Vector.! constructorIndex of
                        Strict.Nothing -> []
                        Strict.Just index -> [(index, selector)]
                combine = \case
                  [index] -> Strict.Just index
                  [] -> Strict.Nothing
                  _ -> error "duplicate selector"
             in -- The evidence a value holds is kept as it is.
                orderListInt' combine (length entries + length asked) selections
        }

mark :: Context s scope -> DataInstance s scope -> ST s ()
mark context DataInstance {constructors} =
  traverse_ (ConstructorInstance.mark context) constructors
