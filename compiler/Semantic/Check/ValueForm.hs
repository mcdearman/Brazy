-- |
-- Whether a definition is already a value, so that evaluating it runs
-- nothing. A strict definition at the top of a module has to be one, as it
-- is laid out as data and nothing runs when the program starts. A value
-- form is a lambda or a function written with its arguments; a literal at a
-- type the compiler knows, where it is written, to be built in; a
-- constructor given all it holds, with a value form in each strict field and
-- anything in each lazy one; or a constructor given only some of what it
-- holds, which is a function.
module Semantic.Check.ValueForm (definition) where

import Data.Foldable (toList)
import qualified Core.Tree.Evidence as Evidence (EvidenceF (..))
import Core.Tree.Instanciation (InstanciationF ((::<>)), StrategyF (Mono))
import qualified Core.Tree.Type as Type (TypeF (..))
import qualified Semantic.Index.Evidence as Evidence (Index (..))
import qualified Semantic.Index.Type2 as Type2
import Semantic.Stage (Check)
import qualified Semantic.Tree.Body as Body (Body (..))
import qualified Semantic.Tree.CallHead as Head (CallHead (..))
import qualified Semantic.Tree.Combinators.Inferred as Inferred (Inferred (..))
import qualified Semantic.Tree.Definition as Definition (Definition (..))
import qualified Semantic.Tree.Definition2 as Definition2 (Definition2 (..))
import qualified Semantic.Tree.Definition3 as Definition3 (Definition3 (..))
import qualified Semantic.Tree.Expression as Semantic (Expression (..), Explicit (..), Field (..))
import qualified Semantic.Tree.Function as Function (Function (..))
import qualified Semantic.Tree.Info.Constructor as ConstructorInfo (ConstructorInfo (..), entryCount)
import qualified Semantic.Tree.RightHandSide as RightHandSide (RightHandSide (..))
import qualified Core.Tree.TypeLambda as TypeLambda (TypeLambdaOver (..))

definition :: Definition3.Definition3 mark layout Check scope -> Bool
definition (Definition3.Label _ named) = definition2 named

definition2 :: Definition2.Definition2 source mark layout Check scope -> Bool
definition2 = \case
  Definition2.Definition written -> clauses written
  -- One of the names a pattern binds is not worked out until the pattern
  -- is matched.
  Definition2.Piece {} -> False
  Definition2.Shared {} -> False
  Definition2.Foreign {} -> False
  Definition2.Exported _ written -> definition2 written

clauses :: Definition.Definition layout Check scope -> Bool
clauses = \case
  Definition.Definition {definition = written} -> function written
  Definition.Alternative {} -> True
  -- What takes a scheme's parameters is a function.
  Definition.Uncurried {} -> True

function :: Function.Function layout Check scope -> Bool
function = \case
  Function.Bound {} -> True
  Function.Plain {rightHandSide = RightHandSide.RightHandSide {body}} -> case body of
    Body.Body {body} -> expression body
    Body.Guards {} -> False

expression :: Semantic.Expression layout Check scope -> Bool
expression = \case
  Semantic.Lambda {} -> True
  Semantic.LambdaCase {} -> True
  Semantic.Uncurried {} -> True
  Semantic.Integer {evidence = Inferred.Solved evidence} -> builtin Type2.Num evidence
  Semantic.Float {evidence = Inferred.Solved evidence} -> builtin Type2.Fractional evidence
  Semantic.Negate {evidence = Inferred.Solved evidence, negative} ->
    builtin Type2.Num evidence && literal negative
  Semantic.Character {} -> True
  Semantic.String {} -> True
  -- What a constructor holds evaluated is given to it that way.
  Semantic.Evaluated {evaluated} -> expression evaluated
  Semantic.Tuple {} -> True
  Semantic.List {} -> True
  Semantic.Annotation {expression = Semantic.Known TypeLambda.TypeLambdaOver {result}} -> expression result
  Semantic.CallHead {callHead = Head.Constructor {constructorInfo = Inferred.Solved info, arguments}} ->
    constructor info (toList arguments)
  Semantic.Record {constructorInfo = Inferred.Solved info, fields} -> record info (toList fields)
  _ -> False
  where
    literal = \case
      Semantic.Integer {} -> True
      Semantic.Float {} -> True
      _ -> False

-- |
-- A constructor with what it is given.
constructor :: ConstructorInfo.ConstructorInfo scope -> [Semantic.Expression layout Check scope] -> Bool
constructor info arguments = case info of
  ConstructorInfo.Newtype -> all expression arguments
  ConstructorInfo.ConstructorInfo {levities} -> fields (toList levities)
  ConstructorInfo.Holding {levities} -> fields (toList levities)
  where
    fields levities
      | length arguments < length levities = True
      | otherwise = and (zipWith field levities arguments)
    field levity argument = lazy levity || expression argument

-- |
-- A constructor with what it is given by field name, as positional
-- arguments are: a strict field needs a value form, and a lazy one takes
-- anything. A field that is not given is bottom, which is no value, and a
-- field given twice is given the last of them, as Core takes it.
record :: ConstructorInfo.ConstructorInfo scope -> [Semantic.Field layout Check scope] -> Bool
record info fields = case info of
  ConstructorInfo.Newtype -> all given [0]
  _ -> and [lazy levity || given index | (index, levity) <- zip [0 .. ConstructorInfo.entryCount info - 1] (toList (ConstructorInfo.levities info))]
  where
    given index = case [field | Semantic.Field {index = index', field} <- fields, index' == index] of
      [] -> False
      written -> expression (last written)

-- |
-- Whether a levity is lazy. One that is a variable counts as strict, as it
-- may turn out to be.
lazy :: Type.TypeF logical scope -> Bool
lazy = \case
  Type.Constructor Type2.Lazy -> True
  _ -> False

-- |
-- Whether the evidence is the instance of a class for one of the types the
-- compiler knows a literal of.
builtin :: Type2.Index scope -> Evidence.EvidenceF logicalEvidence logicalType scope -> Bool
builtin classx = \case
  Evidence.Variable {variable = Evidence.Direct index target, instanciation = _ ::<> Mono {}}
    | index == classx -> target `elem` [Type2.Int, Type2.Integer, Type2.Double, Type2.Float, Type2.Word, Type2.Char]
  _ -> False
