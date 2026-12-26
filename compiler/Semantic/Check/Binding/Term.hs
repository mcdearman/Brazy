{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- What the checker's context holds for a term: how to get its type. The type
-- is rigid for a global definition, and may still hold types being worked
-- out for a local one or for one checked together with others.
module Semantic.Check.Binding.Term where

import Control.Monad.ST (ST)
import Semantic.Check.Binding.Linear (Counted)
import qualified Core.Tree.Forall as Core (mono)
import qualified Core.Tree.Forall as Simple (Forall)
import qualified Core.Tree.Type as Type
import qualified Core.Type.Substitute as Type.Substitute
import Data.Void (Void)
import qualified Semantic.Index.Type2 as Type2
import Semantic.Scope (Environment (..), GroupTerm)
import qualified Semantic.Shift0 as Shift0
import Semantic.Stage (Check)
import Semantic.Tree.Combinators.Inferred (Inferred (Solved))
import Semantic.Tree.Declaration (Declaration (..))
import qualified Semantic.Unify as Unify

data Type s scope
  = Wobbly !(Unify.Forall s scope)
  | Rigid !(Simple.Forall scope)

-- |
-- A term in scope: how to get its type and, for a name that is linear, how
-- its uses are counted (see "Semantic.Check.Linear").
data TermBinding s scope = TermBinding
  { typex :: ST s (Type s scope),
    counted :: !(Maybe (Counted s scope))
  }

-- |
-- A term that is not counted.
uncounted :: ST s (Type s scope) -> TermBinding s scope
uncounted typex = TermBinding {typex, counted = Nothing}

instance Shift0.Functor (Type s) where
  map category = \case
    Wobbly typex -> Wobbly (Type.Substitute.shiftWith category typex)
    Rigid typex -> Rigid (Shift0.map category typex)

instance Shift0.Functor (TermBinding s) where
  map category TermBinding {typex, counted} =
    TermBinding {typex = fmap (Shift0.map category) typex, counted = fmap (Shift0.map category) counted}

global :: Declaration solve Void locality (ST s) layout Check scope -> TermBinding s scope
global Declaration {typex} = uncounted $ do
  typex <- typex
  pure $ Rigid $ case typex of
    Solved typex -> typex

-- |
-- A definition at the top of a module that may be seen at the type it is
-- being solved at, while its group is solved (see
-- "Semantic.Check.Monomorphic").
showing :: ST s (Maybe (Unify.Forall s scope)) -> Declaration solve Void locality (ST s) layout Check scope -> TermBinding s scope
showing shown declaration = uncounted $ do
  shown >>= \case
    Just typex -> pure (Wobbly typex)
    Nothing -> case global declaration of
      TermBinding {typex = rigid} -> rigid

local :: Declaration solve (Unify.Logical s scope) locality (ST s) layout Check scope -> TermBinding s scope
local Declaration {typex} = uncounted $ do
  typex <- typex
  pure $ Wobbly $ case typex of
    Solved typex -> typex

-- |
-- A definition as the definitions it is defined together with see it: of
-- one type. Something is done whenever it is looked at, so that whoever
-- defines them can tell that one of them was used by another.
group :: ST s () -> Unify.Type s scopes -> TermBinding s (GroupTerm ':+ scopes)
group used typex = uncounted $ do
  used
  pure $ Wobbly $ Core.mono (Type.Constructor Type2.Lazy) $ Type.Substitute.shift typex
