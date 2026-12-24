{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- A check, before a program runs, that nothing it makes can come to hold
-- a reference to itself, directly or by way of other blocks. Counting
-- references never frees such a circle, and there is no collector to.
--
-- Why it is enough to look for three things. A block of a running program
-- comes to refer to another in one of four ways:
--
-- * It is made with it: a constructed value its fields, an object what it
--   captures. All of these were made before it, so on their own they can
--   never lead back to it.
-- * It is made with the others of a 'Rec', which may capture each other.
--   Those that capture each other in a circle are a circle as soon as they
--   are made. This is the first thing looked for.
-- * It is a thunk, and is replaced by its value. The value is made by the
--   thunk's code from what the thunk captured and from what is made as it
--   runs. What it captured cannot lead back to it, by the rest of this
--   argument. What is made as it runs can lead back to it only through the
--   consumer it was given, since that is the one thing the code has that is
--   newer than the thunk, and forcing a thunk gives it a consumer that
--   remembers the thunk, to put the value in. A consumer is only ever
--   given a value, and nothing can be read out of one, so it can lead back
--   only if a value that is made holds it: a function or a thunk that
--   captures a consumer. That is the second thing looked for, wherever it
--   is, since the function may be called inside a thunk.
-- * It is a place that can be written, a reference or an array, and a
--   value is written to it. If the value leads back to the place, that is
--   a circle the program makes itself, as a reference counted cell that is
--   written to is in Rust. What a place holds is not known here, since
--   AxCut has no types, so each write is told of as the third thing, and
--   not counted as a fault.
--
-- What is at the top of a program is never freed, so a circle that goes
-- through a definition at the top is no fault. A definition is not
-- captured: it is named where it is used.
module AxCut.Cycles (Finding (..), Cause (..), findings, faulty, describe) where

import AxCut.Tree
  ( Clause (..),
    Method (..),
    Object (..),
    Recursive (..),
    Statement (..),
    Wholly (..),
  )
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Generate.Global (Global)
import qualified Sequent.Primitive as Primitive
import Sequent.Runtime (showGlobal)
import Sequent.Tree (separator)

-- |
-- Something found: the definition it is in, the objects it is inside, the
-- outermost first, and what it is.
data Finding = Finding !Global [Text] !Cause

data Cause
  = -- | Objects made together, of which these capture each other in a
    -- circle.
    Round [Text]
  | -- | A function or a thunk that captures consumers.
    Holds !Text [Text]
  | -- | A write to a place, by the primitive of this name.
    Writes !Text

-- |
-- Whether a finding is a circle the compiler would make, and not one that
-- the program may make itself.
faulty :: Finding -> Bool
faulty (Finding _ _ cause) = case cause of
  Writes _ -> False
  _ -> True

-- |
-- What is found in some definitions.
findings :: Map Global Object -> [Finding]
findings definitions = do
  (global, definition) <- Map.toList definitions
  inObject global [] Set.empty definition

-- |
-- What is found in an object, given what it is inside and which of the
-- names around it are consumers.
inObject :: Global -> [Text] -> Set Text -> Object -> [Finding]
inObject global inside around Object {method, parameters, captured, body, whole} =
  statement global inside consumers body
    ++ foldMap (\Wholly {wholeParameters, wholeBody} -> statement global inside (enter wholeParameters) wholeBody) whole
  where
    held = Set.fromList captured `Set.intersection` around
    enter given = held <> case method of
      Return -> Set.empty
      _ -> Set.fromList (drop (length given - 1) given)
    consumers = enter parameters

-- |
-- What is found in a statement, given which of the names it is given are
-- consumers.
statement :: Global -> [Text] -> Set Text -> Statement -> [Finding]
statement global inside consumers = \case
  Substitute pairs rest ->
    let renamed = Set.fromList [new | (new, old) <- pairs, Set.member old consumers]
     in statement global inside renamed rest
  Let name _ _ rest -> statement global inside (Set.delete name consumers) rest
  Switch clauses otherwise ->
    concat [statement global inside (consumers Set.\\ Set.fromList names) body | Clause _ names body <- clauses]
      ++ foldMap (statement global inside consumers) otherwise
  New name made rest
    -- The function that goes on from where a catch was begun holds the
    -- consumer there, and is given to the runtime at once. The runtime
    -- keeps it beside what is running, where no value holds it, and gives
    -- it back as the catch ends, to be called or given up at once.
    | pushed name rest ->
        inObject global (inside ++ [name]) consumers made
          ++ statement global inside (after name made consumers) rest
    | otherwise ->
        examine name made
          ++ statement global inside (after name made consumers) rest
  Invoke _ -> []
  Force -> []
  Literal name _ rest -> statement global inside (Set.delete name consumers) rest
  Global name _ _ rest -> statement global inside (Set.delete name consumers) rest
  Primitive name primitive rest ->
    let written = case primitive of
          Primitive.Foreign outside _
            | outside `elem` map Text.pack ["write_ref", "array_write"] -> [Finding global inside (Writes outside)]
          _ -> []
     in written ++ statement global inside (Set.delete name consumers) rest
  Rec recursives rest ->
    let names = Set.fromList [name | Recursive {name} <- recursives]
        -- The objects made here that are consumers.
        made = Set.fromList [name | Recursive {name, object = Object {method = Return}} <- recursives]
        scope = (consumers Set.\\ names) <> made
        graph = Map.fromList [(name, others) | Recursive {name, others} <- recursives]
     in [Finding global inside (Round circle) | circle <- rounds graph]
          ++ concat
            [ holds name madex scope ++ inObject global (inside ++ [name]) scope madex
              | Recursive {name, object = madex} <- recursives
            ]
          ++ statement global inside scope rest
  Abort -> []
  Halt -> []
  where
    -- What is found in an object that is made, and in what it captures.
    examine name madex = holds name madex consumers ++ inObject global (inside ++ [name]) consumers madex
    -- Which names are consumers once an object is made.
    after name Object {method} consumers = case method of
      Return -> Set.insert name consumers
      _ -> Set.delete name consumers
    -- A function or a thunk that captures consumers.
    holds name Object {method, captured} around = case method of
      Return -> []
      _ -> case filter (`Set.member` around) captured of
        [] -> []
        held -> [Finding global inside (Holds name held)]

-- |
-- Whether a value that was just made is given to the runtime to keep while
-- a catch is under way, and to nothing else: what comes after it only puts
-- the values in order, and then gives it to @catch_push@ as one of the last
-- two. As it is made it is the last.
pushed :: Text -> Statement -> Bool
pushed = go True
  where
    go atEnd name = \case
      Substitute pairs rest -> case [new | (new, old) <- pairs, old == name] of
        [new] -> go (new `elem` drop (length pairs - 2) (map fst pairs)) new rest
        _ -> False
      Primitive _ (Primitive.Foreign outside 2) _ -> atEnd && outside == Text.pack "catch_push"
      _ -> False

-- |
-- The circles of a graph: the sets of nodes each of which reaches every
-- other and itself.
rounds :: Map Text [Text] -> [[Text]]
rounds graph = go (Map.keys graph)
  where
    reach start = walk Set.empty (Map.findWithDefault [] start graph)
    walk seen = \case
      [] -> seen
      next : rest
        | Set.member next seen -> walk seen rest
        | otherwise -> walk (Set.insert next seen) (Map.findWithDefault [] next graph ++ rest)
    go = \case
      [] -> []
      node : rest
        | Set.member node (reach node) ->
            let circle = [other | other <- node : rest, Set.member other (reach node), Set.member node (reach other)]
             in circle : go (filter (`notElem` circle) rest)
        | otherwise -> go rest

-- |
-- A finding, as a line to be read.
describe :: Finding -> String
describe (Finding global inside cause) =
  concat
    [ "in ",
      dropWhile (== '@') (showGlobal global),
      concat [", inside " ++ readable name | name <- take 1 (reverse inside)],
      ": ",
      case cause of
        Round circle ->
          "the objects " ++ listed circle ++ " are made together and capture each other in a circle"
        Holds name held ->
          readable name ++ " is a function or a thunk that captures the consumers " ++ listed held
        Writes name ->
          "a value is written to a place by " ++ Text.unpack name ++ ", and could lead back to it"
    ]
  where
    listed = unwords . map readable
    readable = map (\c -> if c == separator then '.' else c) . Text.unpack
