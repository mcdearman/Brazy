{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- Core to the sequent calculus.
--
-- This was written after the Javascript generator there used to be, case
-- for case, so that the two agreed on what a program means. Where that
-- built an expression, this builds a statement that hands its value to a
-- consumer.
--
-- The whole program is translated at once, and only the definitions that
-- the one it starts at can reach are kept.
module Sequent.FromCore (generate, complete, definitionOf, Unit (..), Unshared (..), unit, units, reached, start) where

import Control.Monad (guard, replicateM)
import Control.Monad.ST (ST, runST)
import Core.Representation (Representation (..))
import qualified Core.Representation as Representation (fields, ofLevity)
import qualified Core.Foreign as Foreign
import Core.Tree.Constraints (ConstraintsF (..))
import Core.Tree.Declaration (Declaration (..))
import Core.Tree.Declarations (Declarations (..))
import qualified Core.Tree.Declarations as Declarations (groups, none, selfUsing, strict)
import Core.Tree.Evidence (Evidence)
import qualified Core.Tree.Evidence as Evidence (EvidenceF (..))
import Core.Tree.EvidenceSet (EvidenceSet (..))
import Core.Tree.Expression (Expression)
import qualified Core.Tree.Expression as Core (Expression (..), Number (..))
import Core.Tree.Instance (Instance (..))
import Core.Tree.Instanciation (Instanciation, InstanciationF ((::<>)), StrategyF (Instanciation))
import qualified Core.Tree.Instanciation as Instanciation
import Core.Tree.MethodConcrete (MethodConcrete (..))
import qualified Core.Tree.Module as Core (Module (..))
import Core.Tree.Statements (Statements)
import qualified Core.Tree.Statements as Statements (Statements (..))
import Core.Tree.Forall (Forall, ForallOver (..))
import qualified Core.Tree.Type as Core.Type
import qualified Core.Tree.Type as Type.Core (Type)
import Core.Tree.TypeDeclaration (TypeDeclaration (..))
import Core.Tree.TypeLambda (TypeLambda, TypeLambdaOver (..))
import Data.Char (ord)
import Data.Foldable (foldrM, toList)
import Data.Ratio ((%))
import Data.List (nub)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text, pack, unpack)
import qualified Data.Text as Text (takeWhile)
import Data.Traversable (for)
import Data.Vector (Vector)
import qualified Data.Vector as Vector
import qualified Generate.Binding.Evidence as Evidence (Binding (..))
import qualified Generate.Binding.Term as Term (Binding (..), renew)
import qualified Generate.Binding.Type as Type
import Generate.Context (Context, fresh, singleBinding, strictBinding, (!-), (!=.), (!~))
import qualified Generate.Context as Context
import qualified Generate.Global as Global (Global (..))
import qualified Generate.GlobalType as GlobalType
import qualified Generate.Info as Info
import Generate.Layout (Layout (..))
import qualified Generate.Layout as Layout (arrange)
import qualified Generate.Mangle as Mangle (mangle)
import Generate.LocalType (LocalType (LocalType))
import qualified Generate.LocalType as LocalType
import Generate.Precontext (Precontext (Precontext), definitionKept, precontext)
import qualified Generate.Precontext as Precontext
import GHC.Float (castDoubleToWord64)
import qualified Generate.Variable as Variable (Variable (..))
import qualified Semantic.Index.Constructor as Constructor
import Semantic.Index.Evidence (Index (Direct))
import qualified Semantic.Index.Evidence as Evidence (Index (..))
import qualified Semantic.Index.Method as Method
import qualified Semantic.Index.Selector as Selector
import qualified Semantic.Index.Term as Term (Index)
import Semantic.Index.Type2 (Index (Index, Tuple))
import qualified Semantic.Index.Type2 as Type2 (Index (..))
import Semantic.Scope (Environment ((:+)))
import qualified Semantic.Scope as Scope
import Sequent.Primitive (Primitive (Error, Export, Field))
import Sequent.Borrow (Lending, lending)
import Sequent.Hoist (Unshared (..), hoist)
import Sequent.Accumulate (accumulate)
import Sequent.Common (common)
import Sequent.Inline (copy, inline, isCopy, lastly, specialize, uses)
import qualified Sequent.Uncurry as Uncurry (direct, rewrite, shape, split, whole)
import qualified Sequent.Runtime as Runtime
import Sequent.Simplify (simplify)
import Sequent.Strict (demand, strengthen, valued)
import Sequent.Tree
  ( Alternative (..),
    Binder (..),
    Consumer (..),
    Literal (..),
    Producer (..),
    Program (..),
    Statement (..),
    Strategy (..),
    globals,
    free,
    int63,
    raw,
    separator,
    structTag,
  )

-- |
-- The program that runs a definition, which must be an action.
generate :: Global.Global -> Vector Core.Module -> Program
generate entry modules = fst (complete entry modules)

-- |
-- The same, with which parameters each definition only reads, for where
-- native code is generated: see "Sequent.Borrow".
complete :: Global.Global -> Vector Core.Module -> (Program, Global.Global -> Maybe Lending)
complete entry modules =
  ( Program
      { definitions = reach Map.empty (globals (start entry) <> Set.fromList (kept <> exportsOf (precontext modules) modules [0 .. Vector.length modules - 1])),
        entry = start entry
      },
    lends
  )
  where
    (family, lends) = tablesOf modules
    find global
      | Just found <- family (top global) >>= Map.lookup global = found
      | otherwise = error $ "undefined global: " ++ Runtime.showGlobal global
    reach :: Map Global.Global Producer -> Set Global.Global -> Map Global.Global Producer
    reach known wanted = case Set.minView (Set.filter (`Map.notMember` known) wanted) of
      Nothing -> known
      Just (global, wanted) ->
        let found = find global
         in reach (Map.insert global found known) (wanted <> globals found)

-- |
-- What a program keeps though nothing in it names it: what the compiler
-- puts where patterns run out, which is put there last ("AxCut.Lower").
kept :: [Global.Global]
kept = [Runtime.helperGlobal "patternMatchFail"]

-- |
-- The definitions of some of the modules that C calls by a name, as foreign
-- exports say. Nothing in the program may use them, and they are kept.
exportsOf :: Precontext -> Vector Core.Module -> [Int] -> [Global.Global]
exportsOf Precontext {terms = termNames} modules indexes = do
  index <- indexes
  let Core.Module {name, declarations = Declarations {terms}} = modules Vector.! index
  -- The module of primitives has only what they are said to be.
  if name == Runtime.hazy then [] else pure ()
  (termIndex, Declaration {definition = TypeLambdaOver {result = Core.ForeignExport {}}}) <- zip [0 ..] (toList terms)
  pure (termNames Vector.! index Vector.! termIndex)

-- |
-- What a name is defined as, anywhere in a program. Given the modules alone
-- this is a table, which is worked out once and is lazy in what it holds.
definitionOf :: Vector Core.Module -> Global.Global -> Producer
definitionOf modules = find
  where
    family = familyOf modules
    find global
      | Just found <- family (top global) >>= Map.lookup global = found
      | otherwise = error $ "undefined global: " ++ Runtime.showGlobal global

-- |
-- The definition at the top of a module that a definition came out of.
-- Its name is the first part of theirs.
top :: Global.Global -> Global.Global
top global@Global.Global {name} = global {Global.name = Text.takeWhile (/= separator) name}

-- |
-- A definition at the top of a module as it is compiled: itself, the
-- functions that were taken out of it, and the entries of each that take
-- every argument together. They are all called by its name and then their
-- own, so any of them is found through it.
--
-- There is a table for each module, by the module's name. A module's table
-- is only made when something of the module is asked for: making it has the
-- module checked, and most of a program's packages are never used.
familyOf :: Vector Core.Module -> Global.Global -> Maybe (Map Global.Global Producer)
familyOf modules = fst (tablesOf modules)


tablesOf ::
  Vector Core.Module ->
  (Global.Global -> Maybe (Map Global.Global Producer), Global.Global -> Maybe Lending)
tablesOf modules = (members, borrowed)
  where
    Tables {members, borrowed} = tables modules

-- |
-- What is worked out of some modules for the native pipeline, each a table
-- that is lazy in what it holds.
data Tables = Tables
  { -- | A definition at the top of a module as it is compiled, with what was
    -- taken out of it.
    members :: Global.Global -> Maybe (Map Global.Global Producer),
    -- | Which parameters a definition only reads.
    borrowed :: Global.Global -> Maybe Lending,
    -- | The values of a definition at the top of a module that are no
    -- longer shared with themselves: see "Sequent.Hoist".
    lost :: Global.Global -> [Unshared],
    -- | How many arguments a definition takes at once, if it is a function.
    taken :: Global.Global -> Maybe Int
  }

tables :: Vector Core.Module -> Tables
tables modules = Tables {members = family, borrowed = lends, lost = unshared, taken}
  where
    -- A definition is asked as it is in the end, when a call of it with
    -- every argument has been sent to the entry that takes them together.
    taken global = case family (top global) >>= Map.lookup global of
      Just (Function parameters _ _) -> Just (length parameters)
      _ -> Nothing
    pre = precontext modules
    -- What each definition is as it comes from Core.
    written = Map.fromList $ do
      (index, modulex@Core.Module {name}) <- zip [0 ..] (toList modules)
      pure (name, moduleDefinitions pre index modulex)
    -- With the functions inside it taken out.
    lifted global found =
      let (outer, inner, _) = hoist global found
       in Map.insert global outer inner
    -- The values of a definition that are no longer shared with themselves.
    unshared global@Global.Global {path} =
      case Map.lookup path written >>= Map.lookup global of
        Just found -> let (_, _, lost) = hoist global found in lost
        Nothing -> []
    hoisted = Map.map (Map.mapWithKey lifted) written
    liftedOf global@Global.Global {path}
      | Just found <- Runtime.definition global = Just (lifted global found)
      | otherwise = Map.lookup path hoisted >>= Map.lookup global
    -- How many arguments a definition takes, which is asked of it as it is
    -- before any of its calls are changed.
    known global = liftedOf (top global) >>= Map.lookup global >>= Uncurry.shape
    -- With the calls that have every argument sent to the entry for them.
    finish members = Map.unions $ do
      (global, found) <- Map.toList members
      let (outer, entry) = Uncurry.split global found
      pure $
        Map.fromList $
          (global, simplify (Uncurry.rewrite known outer))
            : [(name, simplify (Uncurry.rewrite known inner)) | Just (name, inner) <- [entry]]
    finished = Map.map (Map.map finish) hoisted
    familyIn table global@Global.Global {path}
      | Just found <- Runtime.definition global = Just (finish (lifted global found))
      | otherwise = Map.lookup path table >>= Map.lookup global
    memberIn table global = familyIn table (top global) >>= Map.lookup global
    -- With the small functions each calls put where they are called, which
    -- is done a few times over: each time reaches one call further.
    -- The fields of the instances that are known are read as what they
    -- are, before and after, and the calls that then give every argument
    -- to a definition that is known are sent to the entry for them. A
    -- function that calls itself and is given an instance that is known, or
    -- a function written where it is called, is copied for it: see
    -- 'copy'. A copy is a definition of the module it is made in, and of no
    -- other family.
    improve before time =
      let look = memberIn before
          improved once global found =
            simplify . Uncurry.rewrite known . specialize look . simplify $
              inline time look once global (specialize look found)
          improving definitions =
            -- Which definitions of the module are named in one place only,
            -- apart from the entry a function that takes its arguments one
            -- at a time calls for them all.
            let counts =
                  Map.unionsWith
                    (+)
                    [ Map.delete (Uncurry.direct referrer) (uses [found])
                      | members <- Map.elems definitions,
                        (referrer, found) <- Map.toList members
                    ]
                once global = Map.lookup global counts == Just 1
                made = Map.mapWithKey (\top members -> copy time look top (Map.mapWithKey (improved once) members)) definitions
                copies = Map.unions (map snd (Map.elems made))
             in Map.union (Map.map fst made) (Map.mapWithKey Map.singleton copies)
       in Map.map improving before
    -- Then two thunks that work out the same thing are one: see
    -- "Sequent.Common".
    -- And a function that adds a number to what calling itself gives back
    -- is given the sum instead: see "Sequent.Accumulate".
    inlined = Map.map accumulated (Map.map (Map.map (Map.map (simplify . common))) (foldl improve finished [1 .. lastly]))
    accumulated = Map.map $ \members ->
      Map.unions
        [ case accumulate global found of
            Just (start, (copy, worker)) -> Map.fromList [(global, simplify start), (copy, simplify worker)]
            Nothing -> Map.singleton global found
          | (global, found) <- Map.toList members
        ]
    -- Whether calling a definition with every argument runs an action,
    -- which it does when one of the functions it is made of takes none.
    acts global = maybe False (elem 0) (known (Uncurry.whole global))
    -- With what is certain to be evaluated evaluated at once. This is done
    -- twice over as well: what a function is certain to force is worked out
    -- from what the functions it calls were found to force the time before.
    strict (before, others) time =
      let demands = Map.map (Map.map (Map.mapWithKey (demand others acts))) before
          demanded global@Global.Global {path}
            | Just _ <- Runtime.definition (top global) =
                memberIn before global >>= demand (const Nothing) acts global
            | otherwise = Map.lookup path demands >>= Map.lookup (top global) >>= Map.lookup global >>= id
          stronger found = simplify (strengthen time demanded acts found)
       in (Map.map (Map.map (Map.map stronger)) before, demanded)
    (strengthened, demanded) = foldl strict (inlined, const Nothing) [1, 2 :: Int]
    -- An entry that takes every argument is only got to by a call that
    -- names its definition, and each of those now evaluates first what the
    -- entry is certain to force. So the entry takes those as values.
    settle global found
      | Uncurry.whole global /= global,
        Just wanted <- demanded global,
        or wanted =
          simplify (strengthen 4 demanded acts (valued wanted found))
      | otherwise = found
    settled = Map.map (Map.map (Map.mapWithKey settle)) strengthened
    -- The definitions that are written in the sequent calculus call the
    -- others too, and have to call them the same way.
    family global@Global.Global {path}
      | Just found <- Runtime.definition global =
          let stronger = simplify . strengthen 3 demanded acts
           in Just (Map.mapWithKey settle (Map.map stronger (finish (lifted global found))))
      | otherwise = Map.lookup path settled >>= Map.lookup global
    -- Which parameters each only reads. This is also done twice over, so
    -- that a function that passes a parameter on to one that only reads it
    -- is found to only read it too.
    reading others =
      let table = Map.map (Map.map (Map.mapWithKey (lending others))) settled
       in \global@Global.Global {path} ->
            if null (Runtime.definition (top global))
              then Map.lookup path table >>= Map.lookup (top global) >>= Map.lookup global >>= id
              else family (top global) >>= Map.lookup global >>= lending (const Nothing) global
    lends = reading (reading (const Nothing))

-- |
-- The statement that runs an action and ends the program.
start :: Global.Global -> Statement
start entry = Cut (Global entry) (Force (Apply [] (MuTilde ignored Halt)))
  where
    ignored = Binder {name = pack "_", strategy = ByNeed}

-- |
-- Some modules compiled by themselves, to be linked with others later.
data Unit = Unit
  { -- | Every definition of the modules.
    own :: Map Global.Global Producer,
    -- | The definitions that are made where they are used, which another
    -- unit may have made as well.
    shared :: Map Global.Global Producer,
    -- | The values in the unit's own definitions that are no longer shared
    -- with themselves, to be warned of.
    unshared :: [Unshared],
    -- | Which parameters a definition only reads, whether it is this
    -- unit's or another's: see "Sequent.Borrow". A unit that calls a
    -- definition and the unit that has it are told the same.
    lends :: Global.Global -> Maybe Lending,
    -- | How many arguments a definition takes at once, if it is a function,
    -- whether it is this unit's or another's. A call that gives that many
    -- can go to the definition's code, and has no need to ask the
    -- definition where its code is.
    arities :: Global.Global -> Maybe Int,
    -- | The unit's own definitions that C calls by a name, which are kept
    -- in a program though nothing in it uses them.
    exports :: [Global.Global]
  }

-- |
-- A unit that is a program, with only what the program gets to from where
-- it starts. Nothing outside a program uses what is in it, so the rest is
-- never run: most of it is instances that are derived and never asked for.
reached :: Statement -> Unit -> Unit
reached entry unit@Unit {own, shared, exports} =
  unit {own = Map.restrictKeys own wanted, shared = Map.restrictKeys shared wanted}
  where
    wanted = go Set.empty (Set.toList (globals entry) ++ kept ++ exports)
    go seen = \case
      [] -> seen
      global : rest
        | Set.member global seen -> go seen rest
        | Just found <- Map.lookup global own -> go (Set.insert global seen) (Set.toList (globals found) ++ rest)
        | Just found <- Map.lookup global shared -> go (Set.insert global seen) (Set.toList (globals found) ++ rest)
        -- Some other unit's.
        | otherwise -> go (Set.insert global seen) rest

-- |
-- The modules at some places among all of the modules, as a unit. What they
-- use of other modules is left as names.
unit :: [Int] -> Vector Core.Module -> Unit
unit indexes modules = unitIn (precontext modules) (tables modules) modules indexes

-- |
-- Each of the modules at some places among all of the modules, as a unit of
-- its own. What is worked out of the modules is worked out once for them
-- all.
units :: [Int] -> Vector Core.Module -> [Unit]
units indexes modules = [unitIn pre table modules [index] | index <- indexes]
  where
    pre = precontext modules
    table = tables modules

-- |
-- Some of the modules as a unit, given what is worked out of them all.
unitIn :: Precontext -> Tables -> Vector Core.Module -> [Int] -> Unit
unitIn pre Tables {members = family, borrowed = lends, lost, taken = arities} modules indexes =
  Unit
    { own,
      shared = reach Map.empty (globals (Map.elems own)),
      unshared = concatMap lost names,
      lends,
      arities,
      exports = exportsOf pre modules indexes
    }
  where
    -- The names of every definition at the top of the unit's modules.
    names = do
      index <- indexes
      let modulex@Core.Module {name} = modules Vector.! index
      -- The module of primitives is written out in the sequent calculus.
      if name == Runtime.hazy
        then Map.keys Runtime.fixed
        else Map.keys (moduleDefinitions pre index modulex)
    own = Map.unions $ do
      name <- names
      case family name of
        Just members -> [members]
        Nothing -> error $ "undefined global: " ++ Runtime.showGlobal name
    reach :: Map Global.Global Producer -> Set Global.Global -> Map Global.Global Producer
    reach known wanted = case Set.minView (Set.filter (`Map.notMember` known) wanted) of
      Nothing -> known
      Just (global, wanted)
        -- A copy of a function is made wherever it is used too.
        | not (null (Runtime.generated (top global))) || isCopy global,
          Just members <- family (top global) ->
            reach (Map.union members known) (wanted <> globals (Map.elems members))
        | otherwise -> reach known wanted

-- |
-- Every definition of a module. The map is lazy in its values, so only the
-- definitions that are looked at are translated.
moduleDefinitions :: Precontext -> Int -> Core.Module -> Map Global.Global Producer
moduleDefinitions
  pre@Precontext {terms = termNames, types = typeNames}
  moduleIndex
  Core.Module
    { name,
      declarations = Declarations {terms, classInstances, dataInstances},
      inlinedTerms
    }
    | name == Runtime.hazy = Map.empty
    | otherwise = Map.fromList $ concat [termDefinitions, classDefinitions, dataDefinitions]
    where
      -- An instance, and its methods as definitions of their own if it
      -- needs nothing.
      instanceDefinitions global instancex@Instance {prerequisites = ForallOver {constraints}, members} = case constraints of
        Value {} ->
          (global, runST (globalInstance pre (Just global) instancex)) : do
            (index, method) <- zip [0 ..] (toList members)
            pure (Runtime.member global index, runST (globalMember pre method))
        Constraints {} -> [(global, runST (globalInstance pre Nothing instancex))]
      -- An inline function is put where it is used (see "Core.Inline"),
      -- and is no definition of its own.
      termDefinitions = do
        (termIndex, term) <- zip [0 ..] (toList terms)
        guard (Map.notMember termIndex inlinedTerms)
        let global = termNames Vector.! moduleIndex Vector.! termIndex
        pure (global, runST (globalDeclaration pre global term))
      classDefinitions = do
        (typeIndex, instances) <- zip [0 ..] (toList classInstances)
        (target, instancex) <- Map.toList instances
        let global = typeNames Vector.! moduleIndex Vector.! typeIndex `GlobalType.indexClass` target
        instanceDefinitions global instancex
      dataDefinitions = do
        (typeIndex, instances) <- zip [0 ..] (toList dataInstances)
        (target, instancex) <- Map.toList instances
        let global = typeNames Vector.! moduleIndex Vector.! typeIndex `GlobalType.indexData` target
        instanceDefinitions global instancex

globalDeclaration :: Precontext -> Global.Global -> Declaration Scope.Global -> ST s Producer
globalDeclaration pre global term@Declaration {definition} = do
  context <- Context.start pre
  case definition of
    TypeLambdaOver {constraints = Value {}, result = Core.ForeignExport {foreignCall, exported}} ->
      exportOf (Context.evidenceBindings Vector.empty context) global foreignCall exported
    -- What is not boxed has nowhere to be kept, so it is worked out where it
    -- is used. It is only ever a number or a struct that is written out, as
    -- any strict definition at the top of a module is.
    TypeLambdaOver {constraints = Value {levity}, result}
      | Representation.ofLevity levity /= Boxed -> do
          given <- fresh context
          body <- evaluate (Context.evidenceBindings Vector.empty context) result (Covariable given)
          pure $ Function [] given body
    _ -> declared context term

-- |
-- What C calls by a name, as a foreign export says: a function of the
-- values C gives, which applies what is exported to them, runs that if it
-- is an action, leaves the result for C and stops. C calls its code, which
-- comes back to C when it stops.
exportOf :: Context s scope -> Global.Global -> Foreign.Call -> Expression scope -> ST s Producer
exportOf context global call@Foreign.Call {arguments, action} exported = do
  names <- traverse (const (fresh context)) arguments
  result <- fresh context
  marker <- fresh context
  body <- evaluate context exported (foldr (\name -> Apply [Variable name]) (Runtime.callbackDone action) names)
  pure $
    Function (byValue <$> names) result $
      Primitive (Export call global) [] (MuTilde (byValue marker) body)

globalInstance :: Precontext -> Maybe Global.Global -> Instance Scope.Global -> ST s Producer
globalInstance pre lifted instancex = do
  context <- Context.start pre
  generateInstance context lifted instancex

-- |
-- A method of an instance at the top of a module, as a definition of its
-- own. The instance must need nothing, so that the method needs nothing but
-- what it says it does.
globalMember :: Precontext -> MethodConcrete Scope.Global -> ST s Producer
globalMember pre Definition {definition} = do
  context <- Context.start pre
  declaration (Context.evidenceBindings Vector.empty context) definition

byValue, byNeed :: Text -> Binder
byValue name = Binder {name, strategy = ByValue}
byNeed name = Binder {name, strategy = ByNeed}

-- |
-- What a term variable is, and whether it is known to hold a value.
variable :: Context s scope -> Term.Index scope -> (Producer, Bool)
variable context index = case context !- index of
  Term.Binding {name = Variable.Local name, strict} -> (Variable name, strict)
  Term.Binding {name = Variable.Global global, strict} -> (Global global, strict)
  Term.Bare {representation, words} -> (value representation words, True)
  Term.Constant {} -> error "a definition that is not boxed is evaluated where it is used"

-- |
-- A value that has been evaluated, given the names of the words it is.
value :: Representation -> [Text] -> Producer
value representation words = case (representation, words) of
  (Fields _, _) -> Constructor structTag (map Variable words)
  (_, [word]) -> Variable word
  _ -> error "a value that is not a struct is one word"

-- |
-- What takes a value that has been evaluated, naming the words it is.
taking :: Representation -> [Text] -> Statement -> Consumer
taking representation words body = case (representation, words) of
  (Fields _, _) -> Case [Alternative structTag (map byValue words) body] Nothing
  (_, [word]) -> MuTilde (byValue word) body
  _ -> error "a value that is not a struct is one word"

-- |
-- Names for the words of a value, made of a name.
wordsOf :: Representation -> Text -> [Text]
wordsOf representation name = case representation of
  Boxed -> [name]
  Fields _ ->
    [ word kept (name <> pack ("." ++ show index))
      | (index, kept) <- zip [0 :: Int ..] (Representation.fields representation)
    ]
  _ -> [raw name]
  where
    word Boxed name = name
    word _ name = raw name

-- |
-- New names for the words of a value.
freshWords :: Context s scope -> Representation -> ST s [Text]
freshWords context representation = wordsOf representation <$> fresh context

-- |
-- A name for a value of which these are the words, and whether it has been
-- evaluated. What is not boxed always has.
bindingOf :: Representation -> Bool -> [Text] -> Term.Binding scope
bindingOf representation strict words = case (representation, words) of
  (Boxed, [name]) -> Term.Binding {name = Variable.Local name, strict, delayed = False}
  _ -> Term.Bare {representation, words}

-- |
-- A variable that is not boxed, seen from another scope.
unboxed :: Term.Binding scope -> Maybe (Term.Binding scope')
unboxed = \case
  Term.Binding {} -> Nothing
  binding -> Just (Term.renew binding)

-- |
-- Use a consumer more than once: if it is not a name, give it one.
named :: Context s scope -> Consumer -> (Consumer -> ST s Statement) -> ST s Statement
named context consumer continue = case consumer of
  Covariable {} -> continue consumer
  _ -> do
    name <- fresh context
    body <- continue (Covariable name)
    pure $ Cut (Mu name body) consumer

-- |
-- Use a variable or call a function of evidence.
implicit :: Context s scope -> Bool -> Producer -> Instanciation scope -> Consumer -> ST s Statement
implicit = implicitWith []

-- |
-- Use a variable, or call a function of evidence, given the parameters of
-- its scheme after the evidence, in the same call (see 'applied').
implicitWith :: [Producer] -> Context s scope -> Bool -> Producer -> Instanciation scope -> Consumer -> ST s Statement
implicitWith [] _ False producer (_ ::<> Instanciation.Mono {}) consumer = pure $ Cut producer (Force consumer)
implicitWith [] _ True producer (_ ::<> Instanciation.Mono {}) consumer = pure $ Cut producer consumer
implicitWith extra _ False producer (_ ::<> Instanciation.Mono {}) consumer = pure $ Cut producer (Force (Apply extra consumer))
implicitWith extra _ True producer (_ ::<> Instanciation.Mono {}) consumer = pure $ Cut producer (Apply extra consumer)
implicitWith extra context _ producer (_ ::<> Instanciation arguments) consumer =
  generateEvidences context (toList arguments) $ \arguments ->
    pure $ Cut producer (Apply (arguments ++ extra) consumer)

generateEvidences ::
  Context s scope ->
  [Evidence scope] ->
  ([Producer] -> ST s Statement) ->
  ST s Statement
generateEvidences context list continue = case list of
  [] -> continue []
  head : tail -> generateEvidence context head $ \head ->
    generateEvidences context tail $ \tail -> continue (head : tail)

-- |
-- How the values of a type are laid out, if that is not only as they are
-- written.
layoutOf :: Context s scope -> Type2.Index scope -> Maybe Layout
layoutOf context = \case
  Index index | Type.Binding {layout} <- context !=. index -> layout
  _ -> Nothing

-- |
-- A constructed value, given what each of its fields is.
constructed :: Context s scope -> Constructor.Index scope -> [(Representation, [Producer])] -> Producer
constructed context Constructor.Index {typeIndex, constructorIndex} fields = case layoutOf context typeIndex of
  Just Layout {struct = True} -> Constructor structTag (concatMap snd fields)
  Just _ -> Constructor constructorIndex (Layout.arrange fields)
  Nothing -> Constructor constructorIndex (concatMap snd fields)

-- |
-- An alternative for a constructor, given how each field is kept, whether it
-- has been evaluated, and the names of its words.
alternative :: Context s scope -> Constructor.Index scope -> [(Representation, Bool, [Text])] -> Statement -> Alternative
alternative context Constructor.Index {typeIndex, constructorIndex} fields = case layoutOf context typeIndex of
  Just Layout {struct = True} -> Alternative structTag (concatMap snd binders)
  Just _ -> Alternative constructorIndex (Layout.arrange binders)
  Nothing -> Alternative constructorIndex (concatMap snd binders)
  where
    binders = do
      (representation, strict, words) <- fields
      pure (representation, if strict then map byValue words else map byNeed words)

-- |
-- What the evidence a name stands for is, and whether it is known to hold a
-- value: an instance, or evidence that was passed in.
instanceOf :: Context s scope -> Evidence.Index scope -> (Producer, Bool)
instanceOf context = \case
  Evidence.Direct target (Index index)
    | Type.Binding {dataInstances} <- context !=. index,
      Just binding <- Map.lookup target dataInstances ->
        (fromBinding binding, False)
  Evidence.Direct (Index index) target
    | Type.Binding {classInstances} <- context !=. index,
      Just binding <- Map.lookup target classInstances ->
        (fromBinding binding, False)
  Evidence.Index index
    | Evidence.Binding name <- context !~ index ->
        (Variable name, True)
  Evidence.Direct classx typex -> (Global (Runtime.builtin classx typex), False)
  where
    fromBinding = \case
      Variable.Local name -> Variable name
      Variable.Global global -> Global global

-- |
-- The method of an instance, when the instance is known where the method is
-- used: it is an instance at the top of a module that needs nothing, whose
-- methods are definitions of their own. The instance is then not looked at.
knownMethod :: Context s scope -> Evidence scope -> Int -> Maybe Producer
knownMethod context dictionary index = case dictionary of
  Evidence.Variable {variable = Direct _ (Tuple _)} -> Nothing
  Evidence.Variable {variable = variable@Direct {}, instanciation = _ ::<> Instanciation.Mono {}}
    | (Global global, _) <- instanceOf context variable -> Just (Global (Runtime.member global index))
  _ -> Nothing

-- |
-- A number written in the program, when its type is known to be one whose
-- numbers the program can hold as they are. Otherwise a number is an
-- @Integer@ that is turned into its type as the program runs.
number :: Expression scope -> Maybe Literal
number = \case
  Core.Call
    { function =
        Core.Method
          { method = Method.Index {typeIndex = Type2.Num, methodIndex},
            evidence = Evidence.Variable {variable = Direct Type2.Num target, instanciation = _ ::<> Instanciation.Mono {}}
          },
      argument = Core.Integer {integer}
    }
      | methodIndex == fromInteger' -> case target of
          -- As the instance has it, an Int keeps the low 63 bits.
          Type2.Int -> Just (Int (int63 integer))
          Type2.Integer -> Just (Integer integer)
          Type2.Double -> Just (Double (fromInteger integer))
          Type2.Float -> Just (Double (realToFrac (fromInteger integer :: Float)))
          _ -> Nothing
  -- A number written with a point, at Double or Float, is the number.
  Core.Call
    { function =
        Core.Method
          { method = Method.Index {typeIndex = Type2.Fractional, methodIndex},
            evidence = Evidence.Variable {variable = Direct Type2.Fractional target, instanciation = _ ::<> Instanciation.Mono {}}
          },
      argument = Core.Constructor {arguments}
    }
      | methodIndex == fromRational',
        [TypeLambdaOver {result = Core.Integer {integer = top}}, TypeLambdaOver {result = Core.Integer {integer = bottom}}] <- toList arguments,
        bottom /= 0 -> case target of
          Type2.Double -> Just (Double (fromRational (top % bottom)))
          Type2.Float -> Just (Double (realToFrac (fromRational (top % bottom) :: Float)))
          _ -> Nothing
  _ -> Nothing
  where
    Method.Index {methodIndex = fromInteger'} = Method.fromInteger
    Method.Index {methodIndex = fromRational'} = Method.fromRational

-- |
-- Evaluate evidence. What the continuation is given is a value.
generateEvidence ::
  Context s scope ->
  Evidence scope ->
  (Producer -> ST s Statement) ->
  ST s Statement
generateEvidence context = \case
  Evidence.Variable {variable = Direct classx (Tuple number), instanciation}
    | Just global <- Runtime.tuple classx number -> \continue -> case Instanciation.strategy instanciation of
        Instanciation arguments ->
          generateEvidences context (toList arguments) $ \arguments -> do
            name <- fresh context
            body <- continue (Variable name)
            pure $ Cut (Global global) (Apply arguments (MuTilde (byValue name) body))
        Instanciation.Mono {} -> error "bad tuple instance"
  Evidence.Variable {variable, instanciation} -> \continue -> do
    let (producer, strict) = instanceOf context variable
    case Instanciation.strategy instanciation of
      Instanciation.Mono {}
        | strict -> continue producer
        | otherwise -> do
            name <- fresh context
            body <- continue (Variable name)
            pure $ Cut producer (Force (MuTilde (byValue name) body))
      Instanciation arguments ->
        generateEvidences context (toList arguments) $ \arguments -> do
          name <- fresh context
          body <- continue (Variable name)
          pure $ Cut producer (Apply arguments (MuTilde (byValue name) body))
  Evidence.Super {base, index} -> \continue ->
    generateEvidence context base $ \base -> do
      name <- fresh context
      body <- continue (Variable name)
      pure $ Primitive (Field index) [base] (MuTilde (byValue name) body)
  -- What a value holds is like anything else it holds: not evaluated yet,
  -- unless what named it says it is.
  Evidence.Abstract {count, body} -> \continue -> do
    names <- Vector.replicateM count (fresh context)
    result <- fresh context
    body <- generateEvidence (Context.evidenceBindings names context) body $ \evidence ->
      pure $ Cut evidence (Covariable result)
    name <- fresh context
    rest <- continue (Variable name)
    pure $ Cut (Function (byValue <$> toList names) result body) (MuTilde (byValue name) rest)
  Evidence.Applied {function, arguments} -> \continue ->
    generateEvidence context function $ \function ->
      generateEvidences context arguments $ \arguments -> do
        name <- fresh context
        body <- continue (Variable name)
        pure $ Cut function (Apply arguments (MuTilde (byValue name) body))
  Evidence.Held {term} -> \continue -> do
    let (producer, strict) = variable context term
    if strict
      then continue producer
      else do
        name <- fresh context
        body <- continue (Variable name)
        pure $ Cut producer (Force (MuTilde (byValue name) body))

-- |
-- A lambda, whose parameter is bound by value if the lambda says it is given
-- at the strict levity (see 'Core.parameterLevity').
lambda :: Context s scope -> Representation -> Core.Type.Type scope -> Expression (Scope.SimpleDeclaration ':+ scope) -> ST s Producer
lambda = lambdaWith []

-- |
-- A lambda that may be the head of a definition, given which of the
-- parameters the definition's type gives it are strict, as @!a -> b@ says
-- (see 'strictParameters'), and the levity at which the lambda itself says
-- its parameter is given, as the checker found from the type it was checked
-- against (see 'Core.parameterLevity'). A strict one is bound by value:
-- whatever calls a function of such a type evaluates what it gives first,
-- as the checker marks it to, so what is bound is never a thunk and is never
-- forced. What is not boxed is given as each of the words it is, which are
-- always values. A lambda right inside it takes the next parameter.
--
-- The two say the same where both are known. The type of the definition
-- says more where the compiler wrote the lambda itself, as for the
-- parameters "Core.Eta" adds, which say lazy. The lambda says more where
-- there is no definition's type to go by: a lambda given to a function or
-- given back by one, and a method of an instance or a class's default put
-- in an instance, where the lambda's levity was the class's variable until
-- the default was put there.
lambdaWith :: [Bool] -> Context s scope -> Representation -> Core.Type.Type scope -> Expression (Scope.SimpleDeclaration ':+ scope) -> ST s Producer
lambdaWith stricts context representation given body = do
  let (declared, rest) = case stricts of
        first : others -> (first, others)
        [] -> (False, [])
      strict = declared || given == Core.Type.strict
  (binders, inner) <- case representation of
    Boxed -> do
      name <- fresh context
      pure $
        if strict
          then ([byValue name], strictBinding name context)
          else ([byNeed name], singleBinding name context)
    _ -> do
      words <- freshWords context representation
      pure (map byValue words, Context.single Term.Bare {representation, words} context)
  result <- fresh context
  body <- case body of
    Core.Lambda {representation = innerRepresentation, parameterLevity = innerGiven, body = innerBody}
      | not (null rest) -> do
          function <- lambdaWith rest inner innerRepresentation innerGiven innerBody
          pure $ Cut function (Covariable result)
    _ -> evaluate inner body (Covariable result)
  pure $ Function binders result body

-- |
-- A function of the parameters a scheme names, which takes them all at once
-- after the evidence for what the scheme requires: one function, and not
-- one for each. The parameters are bound by the first so many lambdas of
-- what is under the type lambda (see 'Core.Saturated'), which each say how
-- their parameter is given, as 'lambdaWith' says; their bodies are the body
-- of the one function. There is nothing else for it to be made of, as the
-- checker makes it so, but if a pass has made it something else, it is
-- given the parameters one at a time, as boxed values.
uncurriedFunction :: [Binder] -> Context s scope -> Int -> Expression scope -> ST s Producer
uncurriedFunction before context count uncurried = do
  result <- fresh context
  (binders, body) <- gather context count uncurried result
  let names = [name | Binder {name} <- binders]
  pure $ case body of
    -- A function of no evidence that gives what it takes, as it takes it,
    -- to another that takes no evidence either, as a name given where a
    -- scheme's parameters are wanted is made to (see
    -- "Semantic.Check.Parameters"), is that other.
    Cut producer (Apply given (Covariable result'))
      | null before,
        result' == result,
        [name | Variable name <- given] == names,
        length given == length names,
        unbound names producer ->
          producer
    _ -> Function (before ++ binders) result body
  where
    unbound names = \case
      Global _ -> True
      Variable name -> name `notElem` names
      _ -> False
    gather :: Context s scope' -> Int -> Expression scope' -> Text -> ST s ([Binder], Statement)
    gather context left expression result = case expression of
      _ | left <= 0 -> do
        body <- evaluate context expression (Covariable result)
        pure ([], body)
      Core.Lambda {representation, parameterLevity = given, body} -> do
        (binders, inner) <- parameter context representation (given == Core.Type.strict)
        (rest, statement) <- gather inner (left - 1) body result
        pure (binders ++ rest, statement)
      Core.Join {statements = Statements.Done {done}} -> gather context left done result
      _ -> do
        names <- replicateM left (fresh context)
        body <- evaluate context expression (foldr (\name -> Apply [Variable name]) (Covariable result) names)
        pure (map byNeed names, body)

-- |
-- The binders of a parameter, given how it is kept and whether it is given
-- evaluated, and the context of what is in its scope.
parameter :: Context s scope -> Representation -> Bool -> ST s ([Binder], Context s (Scope.SimpleDeclaration ':+ scope))
parameter context representation strict = case representation of
  Boxed -> do
    name <- fresh context
    pure $
      if strict
        then ([byValue name], strictBinding name context)
        else ([byNeed name], singleBinding name context)
  _ -> do
    words <- freshWords context representation
    pure (map byValue words, Context.single Term.Bare {representation, words} context)

-- |
-- A use of something whose scheme names parameters, given them all at once
-- (see 'Core.Saturated'). Each is given as a function is given its
-- argument: what is not boxed as its words, and anything else as a name for
-- it.
saturate :: Context s scope -> Expression scope -> [Expression scope] -> Consumer -> ST s Statement
saturate context function arguments consumer = go arguments []
  where
    go [] done = applied context function (concat (reverse done)) consumer
    go (argument : rest) done = do
      argument <- delayed context argument
      case argument of
        Variable _ -> go rest ([argument] : done)
        Constructor tag words | tag == structTag -> go rest (words : done)
        Literal (Bits _) -> go rest ([argument] : done)
        _ -> do
          name <- fresh context
          body <- go rest ([Variable name] : done)
          pure $ Cut argument (MuTilde (byNeed name) body)

-- |
-- Call something whose scheme names parameters with the evidence it is
-- taken with and the parameters, in one call: it is one function of both.
applied :: Context s scope -> Expression scope -> [Producer] -> Consumer -> ST s Statement
applied context function extra consumer = case function of
  Core.Variable {variable = index, instanciation} -> do
    let (producer, strict) = variable context index
    case Instanciation.strategy instanciation of
      -- A name that holds what a newtype wrapped is evaluated to the
      -- function first, as where the scheme names no parameters.
      Instanciation arguments
        | Term.Binding {delayed = True} <- context !- index ->
            generateEvidences context (toList arguments) $ \arguments ->
              pure $ Cut producer (Force (Apply (arguments ++ extra) consumer))
      _ -> implicitWith extra context strict producer instanciation consumer
  Core.Method
    { method = Method.Index {methodIndex},
      evidence = dictionary,
      instanciation = instanciation@(_ ::<> arguments),
      constraintCount
    } -> case knownMethod context dictionary methodIndex of
      Just method -> implicitWith extra context False method instanciation consumer
      Nothing -> generateEvidence context dictionary $ \dictionary -> do
        name <- fresh context
        body <- generateEvidences context (evidenceOf arguments) $ \arguments ->
          pure $ Cut (Variable name) (Apply (arguments ++ extra) consumer)
        pure $ Primitive (Field (methodIndex + constraintCount)) [dictionary] (MuTilde (byNeed name) body)
  _ -> error "a scheme's parameters given to what is not a variable or a method"
  where
    evidenceOf = \case
      Instanciation arguments -> toList arguments
      Instanciation.Mono {} -> []

-- |
-- Which of the parameters a type gives a function are strict, as far as
-- it says: one whose scheme is a value at the strict levity, as the
-- parameter of @!a -> b@ is, and as that of @~!s a -> b@ is once @s@ is
-- known to be @Strict@. A levity that
-- is not known counts as lazy, which is always safe: a parameter bound by
-- need may be given a value.
strictParameters :: Forall scope -> [Bool]
strictParameters ForallOver {result} = go result
  where
    go :: Core.Type.TypeF logical scope -> [Bool]
    go = \case
      Core.Type.Function _ _ rest -> False : go rest
      Core.Type.SchemeFunction _ ForallOver {constraints = Value {levity = Core.Type.Constructor Type2.Strict}} rest -> True : go rest
      Core.Type.SchemeFunction _ _ rest -> False : go rest
      _ -> []

-- |
-- The bits of a number of an unboxed type, as a signed number. An @Int#@
-- comes round at 64 bits.
bitsOf :: Core.Number -> Integer
bitsOf = \case
  Core.Whole integer -> signed integer
  Core.Fraction fraction -> signed (toInteger (castDoubleToWord64 (fromRational fraction)))
  where
    signed bits = ((bits + half) `mod` (2 * half)) - half
    half = 2 ^ (63 :: Int)

-- |
-- Something that stands for an expression without evaluating it, and that
-- other things in a binding group can refer to: a function or a thunk.
object :: Context s scope -> Expression scope -> ST s Producer
object = objectWith []

-- |
-- An object that is the definition of a term, given which of the parameters
-- its type gives it are strict (see 'lambdaWith').
objectWith :: [Bool] -> Context s scope -> Expression scope -> ST s Producer
objectWith stricts context = \case
  Core.Lambda {representation, parameterLevity = given, body} -> lambdaWith stricts context representation given body
  -- A newtype is what it wraps.
  Core.Wrap {wrapped = TypeLambdaOver {constraints = Value {}, result}} ->
    object (Context.evidenceBindings Vector.empty context) result
  Core.Wrap {wrapped} -> declaration context wrapped
  Core.Unwrap {expression, instanciation = _ ::<> Instanciation.Mono {}} -> object context expression
  -- A definition with nothing before its @=@ comes from the check as the
  -- one way out of a match that matches nothing, inside the definitions of
  -- a @where@ that has none. What it is is what is inside. A function
  -- written so was a thunk that gave the function: one that called itself
  -- referred to itself, and was made again at every call (see
  -- "Sequent.Hoist"), where written with its arguments it was not.
  -- What it is has the definition's type, so its parameters are strict as
  -- the definition's are.
  Core.Join {statements = Statements.Done {done}} -> objectWith stricts context done
  Core.Join {statements = Statements.Let {declarations, letBody = Statements.Done {done}}}
    | Declarations.none declarations -> do
        (context, _) <- generateDeclarations context declarations
        objectWith stricts context done
  expression -> do
    result <- fresh context
    body <- evaluate context expression (Covariable result)
    pure $ Thunk result body

-- |
-- Something that stands for an expression without evaluating it. Unlike
-- 'object', this can be a variable, a literal or a constructor.
delayed :: Context s scope -> Expression scope -> ST s Producer
delayed context = \case
  expression | Just literal <- number expression -> pure (Literal literal)
  Core.Variable {variable = index, instanciation = _ ::<> Instanciation.Mono {}} ->
    pure $ fst $ variable context index
  Core.Unboxed {number} -> pure (Literal (Bits (bitsOf number)))
  Core.Constructor
    { constructor = Constructor.Index {constructorIndex},
      arguments
    }
      | all lazy arguments -> do
          arguments <- traverse (\TypeLambdaOver {result} -> delayed (Context.evidenceBindings Vector.empty context) result) (toList arguments)
          pure $ Constructor constructorIndex arguments
  Core.Character {character} -> pure $ Literal $ Int $ fromIntegral $ ord character
  Core.Integer {integer} -> pure $ Literal $ Integer integer
  Core.Wrap {wrapped = TypeLambdaOver {constraints = Value {}, result}} ->
    delayed (Context.evidenceBindings Vector.empty context) result
  Core.Unwrap {expression, instanciation = _ ::<> Instanciation.Mono {}} -> delayed context expression
  expression -> object context expression
  where
    lazy = \case
      TypeLambdaOver {constraints = Value {levity}} -> not (Info.strict levity)
      TypeLambdaOver {constraints = Constraints {}} -> False

-- |
-- Evaluate an expression. What the consumer is given is a value.
evaluate :: Context s scope -> Expression scope -> Consumer -> ST s Statement
evaluate context expression consumer = case expression of
  _ | Just literal <- number expression -> pure $ Cut (Literal literal) consumer
  Core.Method
    { method = Method.Index {methodIndex},
      evidence = dictionary,
      instanciation
    }
      | Just method <- knownMethod context dictionary methodIndex ->
          implicit context False method instanciation consumer
  Core.Unboxed {number} -> pure $ Cut (Literal (Bits (bitsOf number))) consumer
  Core.Variable {variable = index}
    | Term.Bare {representation, words} <- context !- index -> pure $ Cut (value representation words) consumer
    | Term.Constant {global} <- context !- index -> pure $ Cut (Global global) (Apply [] consumer)
  Core.Variable {variable = index, instanciation} -> do
    let (producer, strict) = variable context index
    case Instanciation.strategy instanciation of
      -- What a newtype wrapped is evaluated to the function of evidence
      -- that it is.
      Instanciation arguments
        | Term.Binding {delayed = True} <- context !- index ->
            generateEvidences context (toList arguments) $ \arguments ->
              pure $ Cut producer (Force (Apply arguments consumer))
      _ -> implicit context strict producer instanciation consumer
  Core.Method
    { method = Method.Index {methodIndex},
      evidence = dictionary,
      instanciation,
      constraintCount
    } -> generateEvidence context dictionary $ \dictionary -> do
      name <- fresh context
      body <- implicit context False (Variable name) instanciation consumer
      pure $ Primitive (Field (methodIndex + constraintCount)) [dictionary] (MuTilde (byNeed name) body)
  Core.Selector
    { selector = Selector.Index {typeIndex, selectorIndex},
      argument,
      instanciation
    } -> do
      (field, strict) <- case Instanciation.strategy instanciation of
        Instanciation.Mono {levity}
          | Info.strict levity -> pure (consumer, True)
          | otherwise -> pure (Force consumer, False)
        -- A field whose scheme requires something holds a function of the
        -- evidence for it, which is a value. It is given the evidence.
        Instanciation {} -> do
          function <- fresh context
          body <- implicit context True (Variable function) instanciation consumer
          pure (MuTilde (byValue function) body, True)
      case layoutOf context typeIndex of
        Nothing -> do
          name <- fresh context
          evaluate context argument $
            MuTilde (byValue name) (Primitive (Field selectorIndex) [Variable name] field)
        -- Where the field is goes by the constructor, and a struct is taken
        -- apart whatever is wanted of it.
        Just Layout {held} -> do
          alternatives <- for (zip [0 ..] held) $ \(constructorIndex, representations) -> do
            fields <- for (zip [0 ..] representations) $ \(index, representation) -> do
              words <- freshWords context representation
              pure (representation, index == selectorIndex && strict || representation /= Boxed, words)
            let (representation, _, words) = fields !! selectorIndex
                selected into = Cut (value representation words) into
            pure (alternative context Constructor.Index {typeIndex, constructorIndex} fields, selected)
          case alternatives of
            [(alternative, selected)] -> evaluate context argument (Case [alternative (selected field)] Nothing)
            _ -> named context field $ \field ->
              evaluate context argument (Case [alternative (selected field) | (alternative, selected) <- alternatives] Nothing)
  Core.Constructor
    { constructor,
      arguments
    } -> do
      let go [] continue = continue []
          go (definition@TypeLambdaOver {constraints, result} : rest) continue = case constraints of
            Value {levity}
              | Info.strict levity -> do
                  let representation = Representation.ofLevity levity
                  words <- freshWords context representation
                  body <- go rest (continue . ((representation, map Variable words) :))
                  evaluate (Context.evidenceBindings Vector.empty context) result (taking representation words body)
              | otherwise -> do
                  argument <- delayed (Context.evidenceBindings Vector.empty context) result
                  go rest (continue . ((Boxed, [argument]) :))
            -- What requires something is a function of the evidence for it.
            Constraints {} -> do
              function <- declaration context definition
              go rest (continue . ((Boxed, [function]) :))
      go (toList arguments) $ \fields -> pure $ Cut (constructed context constructor fields) consumer
  Core.Integer {integer} -> pure $ Cut (Literal $ Integer integer) consumer
  Core.Character {character} ->
    pure $ Cut (Literal $ Int $ fromIntegral $ ord character) consumer
  Core.Let {declarations, letBody} -> do
    (context, enter) <- generateDeclarations context declarations
    body <- evaluate context letBody consumer
    enter body
  Core.Lambda {representation, parameterLevity = given, body} -> do
    function <- lambda context representation given body
    pure $ Cut function consumer
  Core.Saturated {saturated, given} -> saturate context saturated (toList given) consumer
  Core.Call {function, argument} -> do
    argument <- delayed context argument
    case argument of
      Variable _ -> evaluate context function (Apply [argument] consumer)
      -- What is not boxed is a value already, and is given as it is.
      Constructor tag words | tag == structTag -> evaluate context function (Apply words consumer)
      Literal (Bits _) -> evaluate context function (Apply [argument] consumer)
      -- The argument is made before the function is evaluated. Making it
      -- evaluates nothing, so the order does not matter to the program, but
      -- it lets a value that was just taken apart be built on in place
      -- before control goes anywhere else.
      _ -> do
        name <- fresh context
        body <- evaluate context function (Apply [Variable name] consumer)
        pure $ Cut argument (MuTilde (byNeed name) body)
  Core.Join {statements} ->
    named context consumer $ \consumer -> attempt context statements consumer Abort
  Core.Wrap {wrapped = TypeLambdaOver {constraints = Value {}, result}} ->
    evaluate (Context.evidenceBindings Vector.empty context) result consumer
  Core.Wrap {wrapped} -> do
    producer <- declaration context wrapped
    pure $ Cut producer consumer
  Core.Unwrap {expression, instanciation = _ ::<> Instanciation.Mono {}} -> evaluate context expression consumer
  -- What a newtype holds that requires something is a function of the
  -- evidence for it. It is given the evidence.
  Core.Unwrap {expression, instanciation} -> do
    function <- fresh context
    body <- implicit context True (Variable function) instanciation consumer
    evaluate context expression (MuTilde (byValue function) body)
  Core.Dictionary {evidence} -> generateEvidence context evidence $ \dictionary ->
    pure $ Cut dictionary consumer
  Core.Helper {helperName} -> pure $ Cut (Global (Runtime.helperGlobal (unpack helperName))) (Force consumer)
  Core.Foreign {foreignCall} -> pure $ Cut (Runtime.foreignCall foreignCall) consumer
  Core.ForeignExport {} -> error "a foreign export is only at the top of a module"
  -- An action is a function of nothing, and what it gives may be yet to be
  -- evaluated.
  Core.Run {imperative} -> evaluate context imperative (Apply [] (Force consumer))
  Core.Generalized {definition = definition@TypeLambdaOver {constraints, result}} -> case constraints of
    Value {} -> evaluate (Context.evidenceBindings Vector.empty context) result consumer
    Constraints {} -> do
      function <- declaration context definition
      pure $ Cut function consumer

letRec :: [(Text, Producer)] -> Statement -> Statement
letRec [] body = body
letRec bindings body = LetRec bindings body

-- |
-- Try the statements. The consumer is given the value of the first branch
-- whose patterns all match, and the failure statement runs if there is none.
-- The consumer must be a name and the failure statement must be small,
-- because both are copied into every branch.
attempt :: Context s scope -> Statements scope -> Consumer -> Statement -> ST s Statement
attempt context statements = match (clauses context statements)

-- |
-- A clause: some statements that are tried as a whole, with the names that
-- are in scope for them.
data Clause s where
  Clause :: Context s scope -> Statements scope -> Clause s

-- |
-- The clauses that some statements are, in the order they are tried.
clauses :: Context s scope -> Statements scope -> [Clause s]
clauses context = \case
  Statements.Branch {left, right} -> clauses context left ++ clauses context right
  statements -> [Clause context statements]

-- |
-- Try some clauses in turn, as a tree of tests in which nothing is looked
-- at twice.
--
-- The clauses at the front that each start by testing the same variable
-- are one test of it, with an alternative for each constructor they test it
-- against. The value is then looked at once, and no clause holds it while
-- another is tried, which is what lets it be taken apart in place.
--
-- Clauses that test it against the same constructor share an alternative,
-- and what each goes on to do is tried in turn inside it, in the same way.
-- So a second clause that starts as the first did does not start again: its
-- next test, of another variable or of something inside the constructor,
-- is put together with the first clause's next test. The fields of the
-- constructor have the same names for all of them, which is what lets
-- tests of a field be seen to be tests of the same thing.
--
-- A clause whose test fails without looking at anything else can be passed
-- over, so putting together clauses that were not next to each other
-- changes nothing that is evaluated or the order it is evaluated in.
match :: [Clause s] -> Consumer -> Statement -> ST s Statement
match [] _ failure = pure failure
match (first@(Clause context statements) : later) success failure = case heading first of
  Just (Head name strict _ _ _ _ _) -> do
    let (same, rest) = headed name (first : later)
        tags = nub [tag | Head _ _ tag _ _ _ _ <- same]
    rest <- match rest success failure
    joined context rest $ \failure -> do
      alternatives <- for tags $ \tag -> do
        let chosen = [head | head@(Head _ _ other _ _ _ _) <- same, other == tag]
            entries = concatMap fields (take 1 chosen)
            made = head [made | Head _ _ _ made _ _ _ <- chosen]
        names <- for entries $ \(representation, _) -> freshWords context representation
        body <- match (concatMap (onward names) chosen) success failure
        pure $ made (named' names entries) body
      let test = Case alternatives (Just failure)
      pure $ Cut (Variable name) (if strict then test else Force test)
  Nothing -> do
    rest <- match later success failure
    joined context rest $ \failure -> attemptOne context statements success failure
  where
    named' = zipWith (\words (representation, strict) -> (representation, strict, words))

heading :: Clause s -> Maybe (Head s)
heading (Clause context statements) = peel context statements

-- |
-- The clauses at the front that start by testing a variable, and the rest.
headed :: Text -> [Clause s] -> ([Head s], [Clause s])
headed name = \case
  clause : later
    | Just head@(Head other _ _ _ _ _ _) <- heading clause,
      other == name ->
        let (more, rest) = headed name later
         in (head : more, rest)
  rest -> ([], rest)

-- |
-- How each field of the constructor a clause tests for is kept, and whether
-- it holds a value.
fields :: Head s -> [(Representation, Bool)]
fields (Head _ _ _ _ entries _ _) = entries

-- |
-- What a clause goes on to do when its test has matched, given the names of
-- the constructor's fields.
onward :: [[Text]] -> Head s -> [Clause s]
onward names (Head _ _ _ _ entries inner thenx) =
  clauses (Context.patternBindings (bindingsOf entries names) inner) thenx

-- |
-- What the fields of a constructor are, given the names of the words of each.
bindingsOf :: [(Representation, Bool)] -> [[Text]] -> [Term.Binding scope]
bindingsOf = zipWith (\(representation, strict) words -> bindingOf representation strict words)

-- |
-- How each thing a constructor holds is kept, and whether it is a value,
-- going by its levity. What is not boxed goes by the type's layout: a match
-- that does not use a field need not say what it is.
entriesOf :: (Foldable list) => Context s scope -> Constructor.Index scope -> list (Type.Core.Type scope) -> [(Representation, Bool)]
entriesOf context Constructor.Index {typeIndex, constructorIndex} levities = case layoutOf context typeIndex of
  Just Layout {held} ->
    [ (representation, representation /= Boxed || Info.strict levity)
      | (representation, levity) <- zip (held !! constructorIndex) (toList levities)
    ]
  Nothing -> [(Representation.ofLevity levity, Info.strict levity) | levity <- toList levities]

-- |
-- The first thing a clause does, when that is to test a variable against a
-- constructor: the variable and whether it holds a value, the constructor,
-- and what follows if it matches, with the names that are in scope there.
data Head s where
  Head ::
    !Text ->
    !Bool ->
    !Int ->
    -- | An alternative for the constructor, given its fields.
    ([(Representation, Bool, [Text])] -> Statement -> Alternative) ->
    [(Representation, Bool)] ->
    Context s scope ->
    Statements (Scope.SimplePattern ':+ scope) ->
    Head s

-- |
-- A clause's first test. On the way to it a clause may give other names to
-- variables, which are followed.
peel :: Context s scope -> Statements scope -> Maybe (Head s)
peel context = \case
  Statements.LetOne
    { declaration =
        TypeLambdaOver
          { constraints = Value {},
            result = Core.Variable {variable = index, instanciation = _ ::<> Instanciation.Mono {}}
          },
      body
    }
      | Term.Binding {name = Variable.Local name} <- Context.evidenceBindings Vector.empty context !- index ->
          peel (singleBinding name context) body
      | Just binding <- unboxed (Context.evidenceBindings Vector.empty context !- index) ->
          peel (Context.single binding context) body
  Statements.Bind
    { constructor = constructor@Constructor.Index {constructorIndex},
      levities,
      check = Core.Variable {variable = index, instanciation = _ ::<> Instanciation.Mono {}},
      thenx
    }
      -- A struct is not gone through by its constructor.
      | Term.Binding {name = Variable.Local name, strict} <- context !- index ->
          Just (Head name strict constructorIndex (alternative context constructor) (entriesOf context constructor levities) context thenx)
  _ -> Nothing

-- |
-- Use a statement in more than one place. If it is not small it is named,
-- as a consumer, and what is used is a jump to it.
joined :: Context s scope -> Statement -> (Statement -> ST s Statement) -> ST s Statement
joined context statement continue = case statement of
  Abort -> continue statement
  Cut (Literal _) (Covariable _) -> continue statement
  _ -> do
    label <- fresh context
    ignored <- fresh context
    body <- continue (Cut (Literal $ Int 0) (Covariable label))
    pure $ Cut (Mu label body) (MuTilde (byValue ignored) statement)

attemptOne :: Context s scope -> Statements scope -> Consumer -> Statement -> ST s Statement
attemptOne context statements success failure = case statements of
  Statements.Done {done} -> evaluate context done success
  Statements.Bind
    { constructor = constructor@Constructor.Index {typeIndex},
      levities,
      check,
      thenx
    } -> do
      let entries = entriesOf context constructor levities
      names <- for entries $ \(representation, _) -> freshWords context representation
      thenx <- attempt (Context.patternBindings (bindingsOf entries names) context) thenx success failure
      let fields = zipWith (\words (representation, strict) -> (representation, strict, words)) names entries
          -- A struct has one constructor, so it always matches.
          otherwise' = case layoutOf context typeIndex of
            Just Layout {struct = True} -> Nothing
            _ -> Just failure
      evaluate context check $ Case [alternative context constructor fields thenx] otherwise'
  Statements.Let {declarations, letBody} -> do
    (context, enter) <- generateDeclarations context declarations
    body <- attempt context letBody success failure
    enter body
  -- Another name for a value that is not boxed.
  Statements.LetOne
    { declaration = TypeLambdaOver {constraints = Value {}, result = Core.Variable {variable = index}},
      body
    }
      | Just binding <- unboxed (Context.evidenceBindings Vector.empty context !- index) ->
          attempt (Context.single binding context) body success failure
  Statements.LetOne {declaration = named, body} -> do
    value <- case named of
      TypeLambdaOver {constraints = Value {}, result} ->
        delayed (Context.evidenceBindings Vector.empty context) result
      _ -> declaration context named
    case value of
      -- Another name for a variable is the variable.
      Variable name -> attempt (singleBinding name context) body success failure
      _ -> do
        name <- fresh context
        body <- attempt (singleBinding name context) body success failure
        pure $ Cut value (MuTilde (byNeed name) body)
  -- A name for what something is evaluated to, which it is first.
  Statements.LetStrict {representation, forced, body} -> do
    words <- freshWords context representation
    body <- attempt (Context.single (bindingOf representation True words) context) body success failure
    evaluate context forced (taking representation words body)
  Statements.Branch {left, right} -> do
    -- The right branch is where the left one goes when it fails.
    right <- attempt context right success failure
    joined context right $ \right -> attempt context left success right
  Statements.Bottom -> pure failure

-- |
-- A declaration: a function of its evidence if it has constraints, and
-- otherwise a function or a thunk.
declaration :: Context s scope -> TypeLambda scope -> ST s Producer
declaration = declarationWith []

-- |
-- A declaration of a term, whose type says which of its parameters are
-- strict (see 'lambdaWith').
declared :: Context s scope -> Declaration scope -> ST s Producer
declared context Declaration {definition, typex} = declarationWith (strictParameters typex) context definition

declarationWith :: [Bool] -> Context s scope -> TypeLambda scope -> ST s Producer
declarationWith stricts context TypeLambdaOver {constraints, result = expression} = do
  let count = case constraints of
        Constraints constraints _ -> length constraints
        Value {} -> 0
  names <- Vector.replicateM count (fresh context)
  context <- pure $ Context.evidenceBindings names context
  case constraints of
    Value {} -> objectWith stricts context expression
    -- A function of the parameters a scheme names takes the evidence and
    -- the parameters all at once.
    Constraints _ parameters
      | not (null parameters) ->
          uncurriedFunction (byValue <$> toList names) context (length parameters) expression
    Constraints {} -> do
      result <- fresh context
      body <- case expression of
        Core.Lambda {representation, parameterLevity = given, body} | not (null stricts) -> do
          function <- lambdaWith stricts context representation given body
          pure $ Cut function (Covariable result)
        _ -> evaluate context expression (Covariable result)
      pure $ Function (byValue <$> toList names) result body

-- |
-- The names some declarations give, and what enters them: given a statement
-- in their scope, it makes them and runs it.
generateDeclarations ::
  Context s scope ->
  Declarations (Scope.Declaration ':+ scope) ->
  ST s (Context s (Scope.Declaration ':+ scope), Statement -> ST s Statement)
generateDeclarations context declarations@Declarations {types, terms, classInstances, dataInstances} = do
  -- A local definition is called what the program calls it, with a name of
  -- the compiler's after it to keep it apart from any other of that name.
  variables <- for terms $ \Declaration {name} -> do
    unique <- fresh context
    pure $ Mangle.mangle name <> pack "%" <> unique
  classVariables <- traverse (traverse $ const $ fresh context) classInstances
  dataVariables <- traverse (traverse $ const $ fresh context) dataInstances
  let instances = Vector.zipWith3 localType types classVariables dataVariables
      localType TypeDeclaration {definition} classInstances dataInstances =
        LocalType {classInstances, dataInstances, layout = Precontext.layout definition}
      kept = definitionKept <$> terms
      boxed index = kept Vector.! index == Boxed
      -- The terms in the groups they are made in (see
      -- 'Declarations.groups'). Local instances are made with all the terms
      -- at once, as what they use is not looked at.
      local = all Map.null classInstances && all Map.null dataInstances
      groups = Declarations.groups declarations
      strict index = Declarations.strict (terms Vector.! index)
      -- A strict term that is a group of its own, and does not use itself,
      -- is evaluated where its group is made and bound to its value: it is
      -- never a thunk. A strict term that is a lambda is a function, which
      -- is a value already. What is not boxed is always worked out where it
      -- is entered (see 'entering').
      evaluated index =
        local
          && boxed index
          && strict index
          && [index] `elem` groups
          && not (Declarations.selfUsing declarations index)
      lambda index = case terms Vector.! index of
        Declaration {definition = TypeLambdaOver {constraints = Value {}, result = Core.Lambda {}}} -> True
        _ -> False
      valued = Vector.generate (length terms) $ \index ->
        evaluated index || (local && boxed index && strict index && lambda index)
      -- What is not boxed is the words it is, once it has been evaluated.
      bound index name = case kept Vector.! index of
        Boxed -> Term.Binding {name = Variable.Local name, strict = valued Vector.! index, delayed = False}
        representation -> Term.Bare {representation, words = wordsOf representation name}
  context <- pure $ Context.localBindings (Vector.imap bound variables) instances context
  let made index = case kept Vector.! index of
        Boxed -> do
          value <- declared context (terms Vector.! index)
          pure $ Made (variables Vector.! index) value
        representation -> do
          result <- fresh context
          let Declaration {definition = TypeLambdaOver {result = expression}} = terms Vector.! index
          body <- evaluate (Context.evidenceBindings Vector.empty context) expression (Covariable result)
          pure $ Worked representation (wordsOf representation (variables Vector.! index)) (Mu result body)
      -- What is strict and is a thunk is evaluated once its group is made,
      -- before anything after it.
      forcedAfter group =
        [ variables Vector.! index
        | index <- group,
          boxed index,
          strict index,
          not (valued Vector.! index)
        ]
      instanceBindings variables instances =
        for (zip (toList variables) (toList instances)) $ \(names, instances) ->
          for (Map.toList instances) $ \(index, instancex) -> do
            value <- generateInstance context Nothing instancex
            pure (Made (names Map.! index) value)
      step group rest = case group of
        [index]
          | evaluated index,
            Declaration {definition = TypeLambdaOver {result}} <- terms Vector.! index ->
              evaluate (Context.evidenceBindings Vector.empty context) result (MuTilde (byValue (variables Vector.! index)) rest)
        _ -> do
          locals <- traverse made group
          entering locals <$> forcing context (forcedAfter group) rest
      enter body
        | local = foldrM step body groups
        | otherwise = do
            termBindings <- traverse made [0 .. length terms - 1]
            classBindings <- instanceBindings classVariables classInstances
            dataBindings <- instanceBindings dataVariables dataInstances
            entering (termBindings ++ concat classBindings ++ concat dataBindings)
              <$> forcing context (forcedAfter (concat groups)) body
  pure (context, enter)

-- |
-- A local definition: one that is made, as a function or a thunk, or one of
-- something that is not boxed, which is worked out as it is entered.
data Local
  = Made Text Producer
  | Worked Representation [Text] Producer

-- |
-- Enter some definitions and then run a statement.
--
-- What is not boxed has to be worked out before anything that uses it is
-- made, because what uses it holds its bits. So each in turn is worked out
-- after whatever it needs has been, and after the functions and thunks it
-- needs have been made. One that needs itself has no value, as any other
-- strict definition that needs itself has none.
entering :: [Local] -> Statement -> Statement
entering definitions body = foldr enter body (reverse (last' : steps))
  where
    locals = Map.fromList (zip [0 :: Int ..] definitions)
    places = Map.fromList $ do
      (place, local) <- Map.toList locals
      name <- case local of
        Made name _ -> [name]
        Worked _ words _ -> words
      pure (name, place)
    needs place = case locals Map.! place of
      Made _ made -> used made
      Worked _ _ worked -> used worked
    used made = [place | name <- Set.toList (free made), Just place <- [Map.lookup name places]]
    isWorked place = case locals Map.! place of
      Worked {} -> True
      Made {} -> False
    (done, steps) = foldl (work Set.empty) (Set.empty, []) (filter isWorked (Map.keys locals))
    last' = Group [place | place <- Map.keys locals, Set.notMember place done]
    -- Work one out, given what is being worked out that needs it, what has
    -- been defined, and the steps that did that, the last first.
    work within (done, steps) place
      | Set.member place done = (done, steps)
      | Set.member place within = (done, Never : steps)
      | otherwise =
          let found = reachable done Set.empty (needs place)
              (done', steps') = foldl (work (Set.insert place within)) (done, steps) (filter isWorked (Set.toList found))
              made = [other | other <- Set.toList found, not (isWorked other), Set.notMember other done']
           in (Set.insert place (done' <> Set.fromList made), Work place : Group made : steps')
    -- What is needed, and what the functions and thunks among it need.
    reachable done found = \case
      [] -> found
      place : rest
        | Set.member place found || Set.member place done -> reachable done found rest
        | isWorked place -> reachable done (Set.insert place found) rest
        | otherwise -> reachable done (Set.insert place found) (needs place ++ rest)
    enter step rest = case step of
      Group places -> letRec [(name, made) | place <- places, Made name made <- [locals Map.! place]] rest
      Work place -> case locals Map.! place of
        Worked representation words worked -> Cut worked (taking representation words rest)
        Made {} -> rest
      Never -> Primitive Error [Literal (Text (pack "<<loop>>"))] (Case [] Nothing)

-- |
-- What is done, in turn, to enter some definitions, each by its place among
-- them: some that are made together, one that is worked out, or one that
-- needs itself, after which nothing is.
data Step
  = Group [Int]
  | Work Int
  | Never

-- |
-- Evaluate each of these names, and then run the statement.
forcing :: Context s scope -> [Text] -> Statement -> ST s Statement
forcing context names body = foldrM force body names
  where
    force name body = do
      ignored <- fresh context
      pure $ Cut (Variable name) (Force (MuTilde (byValue ignored) body))

-- |
-- An instance: a constructed value of the evidence for its superclasses and
-- then its methods. It is a thunk, or a function of what it requires.
generateInstance :: Context s scope -> Maybe Global.Global -> Instance scope -> ST s Producer
generateInstance context lifted Instance {evidence = EvidenceSet supers, prerequisites = ForallOver {constraints}, members} = do
  let count = case constraints of
        Constraints count _ -> length count
        Value {} -> 0
  names <- Vector.replicateM count (fresh context)
  context <- pure $ Context.evidenceBindings names context
  result <- fresh context
  body <- generateEvidences context (toList supers) $ \supers -> do
    members <- case lifted of
      -- The methods are definitions of their own, and are only named here.
      Just global -> pure [Global (Runtime.member global index) | index <- [0 .. length members - 1]]
      Nothing -> for (toList members) $ \Definition {definition} ->
        declaration context definition
    pure $ Cut (Constructor 0 (supers ++ members)) (Covariable result)
  pure $ case constraints of
    Value {} -> Thunk result body
    Constraints {} -> Function (byValue <$> toList names) result body
