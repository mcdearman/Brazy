{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Resolves a type: type variables to local indexes, type constructors and
-- classes to their indexes, the builtin kinds such as @Type@ and
-- @Constraint@ to nodes of their own, and promoted data constructors to
-- lifted ones. Infix types are grouped by fixity in
-- "Semantic.Resolve.Temporary.TypeInfix".
module Semantic.Resolve.Go.Type where

import Error (partialSynonym, schemeParametersOff)
import Syntax.Extensions (Extensions (schemeParameters))
import qualified Semantic.Index.Constructor as Constructor
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Index.Type3 as Type3
import Semantic.Resolve.Context ((!$), (!=*~))
import qualified Semantic.Resolve.Context as Resolved (Context (extensions), (!=.*))
import {-# SOURCE #-} qualified Semantic.Resolve.Go.Scheme as Scheme (resolve)
import {-# SOURCE #-} qualified Semantic.Resolve.Temporary.TypeInfix as Infix (fix, resolve)
import Semantic.Stage (Equal (..), Resolve)
import Semantic.Tree.Type (Synonym (..), Type (..))
import Syntax.Position (Position)
import qualified Data.Strict.Maybe as Strict
import qualified Syntax.Tree.Type as Syntax (Multiplicity (..), Type (..))
import qualified Syntax.Tree.TypeInfix as Syntax.TypeInfix
import Prelude hiding (Bool (False, True))

resolve :: Resolved.Context scope -> Syntax.Type Position -> Type Position Resolve scope
resolve context = \case
  Syntax.Variable {startPosition, variable} ->
    Variable
      { startPosition,
        variable = context !$ variable
      }
  Syntax.Constructor {startPosition = constructorPosition@startPosition, constructor} ->
    case context Resolved.!=.* constructor of
      Type3.Index constructor ->
        Constructor
          { startPosition,
            constructorPosition,
            constructor,
            synonym = NoSynonym
          }
      Type3.Type -> SmallType {startPosition}
      Type3.Constraint -> Constraint {startPosition}
      Type3.Small -> Small {startPosition, unsupported = Refl}
      Type3.Large -> Large {startPosition, unsupported = Refl}
      Type3.Universe -> Universe {startPosition, unsupported = Refl}
      Type3.Levity -> Levity {startPosition}
      Type3.Multiplicity -> Multiplicity {startPosition}
      Type3.Representation -> Representation {startPosition}
      -- It is a kind only once it is given a representation.
      Type3.Represented -> partialSynonym startPosition
  Syntax.Unit {startPosition = constructorPosition@startPosition} ->
    Constructor
      { startPosition,
        constructorPosition,
        constructor = Type2.Tuple 0,
        synonym = NoSynonym
      }
  Syntax.Arrow {startPosition = constructorPosition@startPosition} ->
    Constructor
      { startPosition,
        constructorPosition,
        constructor = Type2.Arrow,
        synonym = NoSynonym
      }
  Syntax.Listing {startPosition = constructorPosition@startPosition} ->
    Constructor
      { startPosition,
        constructorPosition,
        constructor = Type2.List,
        synonym = NoSynonym
      }
  Syntax.Tupling {startPosition = constructorPosition@startPosition, count} ->
    Constructor
      { startPosition,
        constructorPosition,
        -- A comma between each two of what it holds.
        constructor = Type2.Tuple (count + 1),
        synonym = NoSynonym
      }
  Syntax.List {startPosition, element} ->
    List
      { startPosition,
        element = resolve context element
      }
  Syntax.Tuple {startPosition, elements} ->
    Tuple
      { startPosition,
        elements = fmap (resolve context) elements
      }
  Syntax.Call {startPosition, function = Syntax.Constructor {constructor}, argument}
    | Type3.Represented <- context Resolved.!=.* constructor ->
        Represented
          { startPosition,
            representation = resolve context argument
          }
  Syntax.Call {startPosition, function, argument} ->
    Call
      { startPosition,
        function = resolve context function,
        argument = resolve context argument
      }
  Syntax.Function {startPosition, parameter, operatorPosition, multiplicity, result} ->
    Function
      { startPosition,
        parameter = resolve context parameter,
        operatorPosition,
        multiplicity = resolveMultiplicity context multiplicity,
        result = resolve context result
      }
  Syntax.StrictFunction {startPosition, parameter, operatorPosition, multiplicity, result} ->
    StrictFunction
      { startPosition,
        parameter = resolve context parameter,
        operatorPosition,
        multiplicity = resolveMultiplicity context multiplicity,
        result = resolve context result
      }
  -- An ST arrow is kept as it is written, as the builtin type of ST arrows
  -- given what it is made of: the checker takes it to be a function whose
  -- result is an action in its region.
  Syntax.RegionFunction {startPosition, parameter, operatorPosition, region, result} ->
    let call function argument = Call {startPosition, function, argument}
        arrow =
          Constructor
            { startPosition = operatorPosition,
              constructorPosition = operatorPosition,
              constructor = Type2.STArrow,
              synonym = NoSynonym
            }
     in arrow `call` resolve context parameter `call` resolve context region `call` resolve context result
  Syntax.SchemeFunction {startPosition, parameterScheme, operatorPosition, multiplicity, result} ->
    SchemeFunction
      { startPosition,
        parameterScheme = Scheme.resolve context parameterScheme,
        operatorPosition,
        multiplicity = resolveMultiplicity context multiplicity,
        result = resolve context result
      }
  Syntax.Anonymous {startPosition, existential, inner} ->
    Anonymous {startPosition, existential, inner = resolve context inner}
  Syntax.Parameters {startPosition, count, inner}
    | not (schemeParameters (Resolved.extensions context)) -> schemeParametersOff startPosition
    | otherwise -> Parameters {startPosition, count, inner = resolve context inner}
  Syntax.Quantified {startPosition, scheme} ->
    Quantified
      { startPosition,
        scheme = Scheme.resolve context scheme
      }
  Syntax.Lifted {startPosition = constructorPosition@startPosition, lifted} ->
    Constructor
      { startPosition,
        constructorPosition,
        constructor = Type2.Lifted (context !=*~ lifted),
        synonym = NoSynonym
      }
  Syntax.LiftedCons {startPosition = constructorPosition@startPosition} ->
    Constructor
      { startPosition,
        constructorPosition,
        constructor = Type2.Lifted Constructor.cons,
        synonym = NoSynonym
      }
  Syntax.LiftedList {startPosition = constructorPosition@startPosition, items}
    | null items ->
        Constructor
          { startPosition,
            constructorPosition,
            constructor = Type2.Lifted Constructor.nil,
            synonym = NoSynonym
          }
    | otherwise ->
        LiftedList
          { startPosition,
            items = resolve context <$> items
          }
  Syntax.Infix {startPosition, left, operator, right} ->
    Infix.fix operators
    where
      operators =
        Infix.resolve context $
          Syntax.TypeInfix.Infix
            { startPosition,
              left,
              operator,
              right
            }
  Syntax.Operator {startPosition, left, typeOperator, right} ->
    Infix.fix operators
    where
      operators =
        Infix.resolve context $
          Syntax.TypeInfix.Operator
            { startPosition,
              left,
              typeOperator,
              right
            }
  Syntax.InfixCons {startPosition, head, operatorPosition, tail} ->
    Infix.fix operators
    where
      operators =
        Infix.resolve context $
          Syntax.TypeInfix.InfixCons
            { startPosition,
              head,
              operatorPosition,
              tail
            }
  Syntax.Type {startPosition, universe} ->
    Type
      { startPosition,
        universe = resolve context universe,
        unsupported = Refl
      }
  Syntax.Star {startPosition} -> SmallType {startPosition}

-- |
-- The multiplicity written on an arrow: @%1@ is @One@, and any other is the
-- type it is written as. Where none is written, it is @Many@, which is
-- 'Strict.Nothing'.
resolveMultiplicity :: Resolved.Context scope -> Maybe (Syntax.Multiplicity Position) -> Strict.Maybe (Type Position Resolve scope)
resolveMultiplicity context = \case
  Nothing -> Strict.Nothing
  Just (Syntax.Linear startPosition) ->
    Strict.Just
      Constructor
        { startPosition,
          constructorPosition = startPosition,
          constructor = Type2.MultiplicityOne,
          synonym = NoSynonym
        }
  Just (Syntax.Multiplicity _ multiplicity) -> Strict.Just (resolve context multiplicity)
