-- |
-- Take the functions that are defined inside a definition out to the top of
-- the program.
--
-- A function in a @let@ or a @where@ is an object that is made each time
-- control passes it, and one that calls itself is an object that holds
-- itself, which counting references never frees. At the top of the program
-- a function is made once, what uses it knows exactly which function it is,
-- and nothing holds anything.
--
-- A function that mentions no variable of the definition it is in goes as
-- it is. One that does is given those variables as arguments, before its
-- own, and every use of it passes them: this is lambda lifting. A function
-- is given what the functions it calls use as well, to pass on, so those
-- that call each other are given the same variables.
--
-- What is taken out is called by the whole path to it: the name of the
-- definition it was in, and then its own, with 'separator' between. So no
-- two can be called the same, whatever they were called where they were.
--
-- A thunk is left where it is. At the top it would be worked out once and
-- then kept for as long as the program runs.
--
-- The exception is a thunk that refers to itself, by itself or by way of
-- the others it is defined with. As an object it would hold itself, and
-- nothing in a compiled program frees that. There are two cases.
--
-- One that uses nothing of where it is goes to the top after all. A
-- definition at the top may refer to itself, since it is never freed, and
-- it is still worked out once.
--
-- One that does use variables of where it is cannot go there as a value.
-- It goes as a function of those variables that works the value out, and
-- each place it refers to itself becomes a new thunk that calls the
-- function again. So nothing refers back to itself, but the value is worked
-- out afresh where it looks at itself: it is no longer shared with itself.
-- This is @fix f = f (fix f)@ where the program had
-- @fix f = let x = f x in x@. Each one is told of, so that it can be warned
-- about.
--
-- Where it refers to itself inside a function or a thunk that it holds,
-- such as a method of a local instance that uses the instance, that
-- function may be called many times. So there the new thunk is made once,
-- with the value, and every call shares it: the value refers to a copy of
-- itself, which is worked out the first time it is wanted, and that copy to
-- a copy of its own, made only if it is wanted in turn. A local instance is
-- then built once each time the function it is in is called, and once more
-- for each depth at which its methods use it.
module Sequent.Hoist (hoist, Unshared (..)) where

import Control.Monad.ST (ST, runST)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.STRef (modifySTRef', newSTRef, readSTRef)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Traversable (for)
import qualified Generate.Global as Global (Global (..))
import Sequent.Tree
  ( Alternative (..),
    Binder (..),
    Consumer (..),
    Producer (..),
    Statement (..),
    Strategy (..),
    free,
    separator,
  )

-- |
-- A value that is no longer shared with itself: the definition it is in,
-- by its whole path, and what it is called there.
data Unshared = Unshared !Global.Global !Text

-- |
-- A definition without what could be taken out of it, what was taken out,
-- each a definition, and the values that are no longer shared with
-- themselves.
hoist :: Global.Global -> Producer -> (Producer, Map Global.Global Producer, [Unshared])
hoist global producer = runST (hoist' global producer)

hoist' :: Global.Global -> Producer -> ST s (Producer, Map Global.Global Producer, [Unshared])
hoist' Global.Global {path, name} producer = do
  out <- newSTRef Map.empty
  unshared <- newSTRef []
  let -- The path so far is the name of the definition and of every binding
      -- that has been gone into.
      producerx prefix = \case
        Constructor tag fields -> Constructor tag <$> traverse (producerx prefix) fields
        Mu covariable body -> Mu covariable <$> statement prefix body
        Function parameters covariable body -> Function parameters covariable <$> statement prefix body
        Thunk covariable body -> Thunk covariable <$> statement prefix body
        other -> pure other
      consumer prefix = \case
        MuTilde binder body -> MuTilde binder <$> statement prefix body
        Case alternatives otherwise -> do
          alternatives <- for alternatives $ \(Alternative tag binders body) ->
            Alternative tag binders <$> statement prefix body
          otherwise <- traverse (statement prefix) otherwise
          pure $ Case alternatives otherwise
        Apply arguments result -> Apply <$> traverse (producerx prefix) arguments <*> consumer prefix result
        Force result -> Force <$> consumer prefix result
        other -> pure other
      statement prefix = \case
        Cut left right -> Cut <$> producerx prefix left <*> consumer prefix right
        Primitive primitive arguments result ->
          Primitive primitive <$> traverse (producerx prefix) arguments <*> consumer prefix result
        LetRec bindings body -> do
          bindings <- for bindings $ \(local, value) -> do
            value <- producerx (Text.snoc prefix separator <> local) value
            pure (local, value)
          body <- statement prefix body
          let global local = Global.Global {path, name = Text.snoc prefix separator <> local}
              names = Set.fromList (map fst bindings)
              -- The thunks that refer to themselves.
              circular = Set.fromList [local | (local, Thunk {}) <- bindings, Set.member local (reached bindings local)]
              moved = closed circular bindings
              -- Of the rest, the functions that can be given what they use,
              -- and the thunks that refer to themselves, which are made
              -- functions of what they use.
              lifting = Set.fromList $ do
                (local, value) <- bindings
                let liftable = case value of
                      Function {} -> Set.null (continuations value)
                      _ -> Set.member local circular
                if Set.notMember local moved && liftable
                  then [local]
                  else []
              again = Set.intersection lifting circular
              -- What each uses of where it is, and what the others it
              -- calls use, which it passes on to them. Those that call each
              -- other are given the same. Giving all of them everything any
              -- of them uses would give a thunk that calls one of them
              -- itself, when another uses the thunk, and it would hold
              -- itself.
              given local =
                Set.toList $
                  foldMap free [value | (other, value) <- bindings, Set.member other (calls local)]
                    Set.\\ Set.union moved lifting
              calls = called lifting bindings
              renamed = Map.fromList $ do
                local <- Set.toList names
                if Set.member local moved
                  then [(local, Top (global local))]
                  else
                    if Set.member local again
                      then [(local, Again (global local) (given local))]
                      else
                        if Set.member local lifting
                          then [(local, Lifted (global local) (given local))]
                          else []
              -- Outside what is taken out, a thunk that was made a function
              -- is still one thunk with its own name, so that it is worked
              -- out once for everything that is not itself.
              outside = Map.filter (not . isAgain) renamed
              parameters local = [Binder {name = variable, strategy = ByNeed} | variable <- given local]
              (out', kept) = foldr part ([], []) bindings
              part (local, value) (out', kept) = case Map.lookup local renamed of
                Just (Top name') -> ((name', rename renamed value) : out', kept)
                Just (Lifted name' _) ->
                  let result = local <> Text.pack "%to"
                      lifted = Function (parameters local) result (Cut (rename renamed value) (Covariable result))
                   in ((name', lifted) : out', kept)
                Just (Again name' _) ->
                  let result = local <> Text.pack "%to"
                      -- Inside the functions and thunks the value holds,
                      -- each of the values it refers to is one new thunk,
                      -- made with the value, and not one each time they
                      -- are called.
                      shared =
                        Map.fromList
                          [ (other, Shared (other <> Text.pack "%self"))
                          | other <- Set.toList again
                          ]
                      inner = rename renamed $ case value of
                        Thunk covariable body -> Thunk covariable (inside shared body)
                        other -> inside shared other
                      selves = [other | other <- Set.toList again, Set.member (other <> Text.pack "%self") (free inner)]
                      -- The function works out what the thunk would have.
                      worked = case inner of
                        Thunk inner evaluate -> Cut (Mu inner evaluate) (Covariable result)
                        other -> Cut other (Force (Covariable result))
                      self other body =
                        let again = other <> Text.pack "%again"
                         in Cut
                              (Thunk again (Cut (Global (global other)) (Apply (map Variable (given other)) (Covariable again))))
                              (MuTilde Binder {name = other <> Text.pack "%self", strategy = ByNeed} body)
                      lifted = Function (parameters local) result (foldr self worked selves)
                   in ((name', lifted) : out', (local, rename renamed (Variable local)) : kept)
                _ -> (out', (local, rename outside value) : kept)
          modifySTRef' out (Map.union (Map.fromList out'))
          modifySTRef' unshared ([Unshared Global.Global {path, name = prefix} local | local <- Set.toList again] ++)
          pure $ case kept of
            [] -> rename outside body
            _ -> LetRec kept (rename outside body)
        Abort -> pure Abort
        Halt -> pure Halt
  producer <- producerx name producer
  found <- readSTRef out
  unshared <- readSTRef unshared
  pure (producer, found, unshared)

-- |
-- The bindings that one refers to, by itself or by way of the others.
reached :: [(Text, Producer)] -> Text -> Set.Set Text
reached bindings start = go Set.empty (uses start)
  where
    names = Set.fromList (map fst bindings)
    uses local = Set.toList (Set.intersection names (foldMap free (lookup local bindings)))
    go seen = \case
      [] -> seen
      local : rest
        | Set.member local seen -> go seen rest
        | otherwise -> go (Set.insert local seen) (uses local ++ rest)

-- |
-- The bindings of some that one reaches by way of those alone, itself
-- among them.
called :: Set.Set Text -> [(Text, Producer)] -> Text -> Set.Set Text
called among bindings start = go Set.empty [start]
  where
    uses local = Set.toList (Set.intersection among (foldMap free (lookup local bindings)))
    go seen = \case
      [] -> seen
      local : rest
        | Set.member local seen -> go seen rest
        | otherwise -> go (Set.insert local seen) (uses local ++ rest)

-- |
-- The bindings that use nothing but each other, of the functions and of
-- the thunks that refer to themselves, which are given.
closed :: Set.Set Text -> [(Text, Producer)] -> Set.Set Text
closed circular bindings = go (Set.fromList [local | (local, Function {}) <- bindings] <> circular)
  where
    go candidates
      | candidates == still = candidates
      | otherwise = go still
      where
        still = Set.fromList $ do
          (local, value) <- bindings
          if Set.member local candidates && free value `Set.isSubsetOf` candidates
            then [local]
            else []

-- |
-- The consumers something uses and does not bind. A function that uses one
-- is left where it is: a consumer cannot be given as an argument. Given
-- one as a function that takes a value to it, it would be a function that
-- holds a consumer again. The only such function is the one a catch goes
-- on from ("Sequent.Runtime"), which is what a catch is, and which
-- "AxCut.Cycles" lets hold one. If another is ever made, that check says
-- where.
class Continuations a where
  continuations :: a -> Set.Set Text

instance (Continuations a) => Continuations [a] where
  continuations = foldMap continuations

instance (Continuations a) => Continuations (Maybe a) where
  continuations = foldMap continuations

instance Continuations Producer where
  continuations = \case
    Constructor _ fields -> continuations fields
    Mu covariable body -> Set.delete covariable (continuations body)
    Function _ covariable body -> Set.delete covariable (continuations body)
    Thunk covariable body -> Set.delete covariable (continuations body)
    _ -> Set.empty

instance Continuations Consumer where
  continuations = \case
    Covariable name -> Set.singleton name
    MuTilde _ body -> continuations body
    Case alternatives otherwise -> continuations alternatives <> continuations otherwise
    Apply arguments result -> continuations arguments <> continuations result
    Force result -> continuations result

instance Continuations Alternative where
  continuations (Alternative _ _ body) = continuations body

instance Continuations Statement where
  continuations = \case
    Cut left right -> continuations left <> continuations right
    Primitive _ arguments result -> continuations arguments <> continuations result
    LetRec bindings body -> continuations (map snd bindings) <> continuations body
    Abort -> Set.empty
    Halt -> Set.empty

-- |
-- What a variable has become.
data Moved
  = -- | A definition at the top.
    Top Global.Global
  | -- | A definition at the top that is first given some variables.
    Lifted Global.Global [Text]
  | -- | A value that is worked out again, by a definition at the top that
    -- is given some variables.
    Again Global.Global [Text]
  | -- | A value that is worked out again, once, by a thunk of this name.
    Shared Text

isAgain :: Moved -> Bool
isAgain = \case
  Again _ _ -> True
  _ -> False

-- |
-- Put what some variables have become in their place.
class Rename a where
  rename :: Map Text Moved -> a -> a

instance (Rename a) => Rename [a] where
  rename renamed = map (rename renamed)

instance (Rename a) => Rename (Maybe a) where
  rename renamed = fmap (rename renamed)

instance Rename Producer where
  rename renamed = \case
    Variable local -> case Map.lookup local renamed of
      Just (Top global) -> Global global
      -- Used as a value: the function it is once it has its variables.
      Just (Lifted global given) ->
        let result = local <> Text.pack "%as"
         in Mu result (Cut (Global global) (Apply (map Variable given) (Covariable result)))
      -- A new thunk, that works the value out when it is wanted.
      Just (Again global given) ->
        let result = local <> Text.pack "%again"
         in Thunk result (Cut (Global global) (Apply (map Variable given) (Covariable result)))
      Just (Shared name) -> Variable name
      Nothing -> Variable local
    Global global -> Global global
    Literal literal -> Literal literal
    Constructor tag fields -> Constructor tag (rename renamed fields)
    Mu covariable body -> Mu covariable (rename renamed body)
    Function parameters covariable body -> Function parameters covariable (rename renamed body)
    Thunk covariable body -> Thunk covariable (rename renamed body)

instance Rename Consumer where
  rename renamed = \case
    Covariable local -> Covariable local
    MuTilde binder body -> MuTilde binder (rename renamed body)
    Case alternatives otherwise -> Case (rename renamed alternatives) (rename renamed otherwise)
    Apply arguments result -> Apply (rename renamed arguments) (rename renamed result)
    Force result -> Force (rename renamed result)

instance Rename Alternative where
  rename renamed (Alternative tag binders body) = Alternative tag binders (rename renamed body)

instance Rename Statement where
  rename renamed = \case
    -- Used where it is called: the variables are passed with the arguments.
    -- It is a function, so it is not forced.
    Cut (Variable local) consumer
      | Just (Lifted global given) <- Map.lookup local renamed ->
          let unforced = case consumer of
                Force inner -> inner
                other -> other
           in Cut (Global global) (Apply (map Variable given) (rename renamed unforced))
    -- Forced where it is used: it is worked out there, with no thunk.
    Cut (Variable local) (Force inner)
      | Just (Again global given) <- Map.lookup local renamed ->
          Cut (Global global) (Apply (map Variable given) (rename renamed inner))
    Cut left right -> Cut (rename renamed left) (rename renamed right)
    Primitive primitive arguments result -> Primitive primitive (rename renamed arguments) (rename renamed result)
    LetRec bindings body ->
      LetRec [(local, rename renamed value) | (local, value) <- bindings] (rename renamed body)
    Abort -> Abort
    Halt -> Halt

-- |
-- Put what some variables have become in their place, only inside the
-- functions and thunks that something holds: what is outside them is worked
-- out where it is, and what is inside them may be worked out many times.
class Inside a where
  inside :: Map Text Moved -> a -> a

instance (Inside a) => Inside [a] where
  inside renamed = map (inside renamed)

instance (Inside a) => Inside (Maybe a) where
  inside renamed = fmap (inside renamed)

instance Inside Producer where
  inside renamed = \case
    Constructor tag fields -> Constructor tag (inside renamed fields)
    Mu covariable body -> Mu covariable (inside renamed body)
    Function parameters covariable body -> Function parameters covariable (rename renamed body)
    Thunk covariable body -> Thunk covariable (rename renamed body)
    other -> other

instance Inside Consumer where
  inside renamed = \case
    Covariable local -> Covariable local
    MuTilde binder body -> MuTilde binder (inside renamed body)
    Case alternatives otherwise -> Case (inside renamed alternatives) (inside renamed otherwise)
    Apply arguments result -> Apply (inside renamed arguments) (inside renamed result)
    Force result -> Force (inside renamed result)

instance Inside Alternative where
  inside renamed (Alternative tag binders body) = Alternative tag binders (inside renamed body)

instance Inside Statement where
  inside renamed = \case
    Cut left right -> Cut (inside renamed left) (inside renamed right)
    Primitive primitive arguments result -> Primitive primitive (inside renamed arguments) (inside renamed result)
    LetRec bindings body ->
      LetRec [(local, inside renamed value) | (local, value) <- bindings] (inside renamed body)
    Abort -> Abort
    Halt -> Halt
