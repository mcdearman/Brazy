-- |
-- Anonymous newtypes, as QML's quantified types are: @newtype t@, a type
-- of its own around @t@, made with @newtype e@ and taken apart with the
-- pattern @newtype p@. What it holds may have a @forall@ of its own,
-- @newtype (forall a. a -> a)@, which is first-class polymorphism with
-- nothing for the checker to guess, or an @exists@, @newtype (exists a.
-- (a, a -> Int))@, which hides the types it names.
--
-- Where it is not known what anonymous newtype is wanted, one is made
-- around what is found, as it is: nothing is generalised, as in QML, where
-- a quantified type is never inferred.
module Semantic.Check.Anonymous (opened, wanted, around) where

import Control.Monad.ST (ST)
import qualified Core.Tree.Type as Core
import Semantic.Check.Context (Context)
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Unify as Unify
import Syntax.Position (Position)

-- |
-- What an anonymous newtype is around, if a type is known to be one, and
-- whether it hides types.
wanted :: Unify.Type s scope -> ST s (Maybe (Bool, Unify.Type s scope))
wanted typex =
  Unify.settle typex >>= \case
    Core.Call function inner ->
      Unify.settle function >>= \case
        Core.Constructor Type2.AnonymousForall -> pure (Just (False, inner))
        Core.Constructor Type2.AnonymousExists -> pure (Just (True, inner))
        _ -> pure Nothing
    _ -> pure Nothing

-- |
-- What an anonymous newtype that is matched is around. A type not known to
-- be one is made one, around a type yet to be found.
opened :: Context s scope -> Position -> Unify.Type s scope -> ST s (Bool, Unify.Type s scope)
opened context position typex =
  wanted typex >>= \case
    Just found -> pure found
    Nothing -> do
      inner <- Unify.fresh Core.typex
      Unify.unify context position typex (around inner)
      pure (False, inner)

-- |
-- An anonymous newtype around a type.
around :: Unify.Type s scope -> Unify.Type s scope
around = Core.Call (Core.Constructor Type2.AnonymousForall)
