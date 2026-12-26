-- |
-- What @import {-# BUILTIN #-}@ brings into scope: the builtin types such as
-- @Char@, @Int@, @Type@ and @ST@, @runST@, and the classes, types and
-- functions that the @Builtin.*@ modules define.
module Semantic.Resolve.Builtin (builtin) where

import {-# SOURCE #-} qualified Builtin.Applicative as Applicative
import {-# SOURCE #-} qualified Builtin.Bool as Bool
import {-# SOURCE #-} qualified Builtin.Bounded as Bounded
import {-# SOURCE #-} qualified Builtin.Enum as Enum
import {-# SOURCE #-} qualified Builtin.Eq as Eq
import {-# SOURCE #-} qualified Builtin.Floating as Floating
import {-# SOURCE #-} qualified Builtin.Foldable as Foldable
import {-# SOURCE #-} qualified Builtin.Fractional as Fractional
import {-# SOURCE #-} qualified Builtin.Functor as Functor
import {-# SOURCE #-} qualified Builtin.Integral as Integral
import {-# SOURCE #-} qualified Builtin.Ix as Ix
import {-# SOURCE #-} qualified Builtin.List as List
import {-# SOURCE #-} qualified Builtin.Monad as Monad
import {-# SOURCE #-} qualified Builtin.MonadFail as MonadFail
import {-# SOURCE #-} qualified Builtin.Monoid as Monoid
import {-# SOURCE #-} qualified Builtin.NonEmpty as NonEmpty
import {-# SOURCE #-} qualified Builtin.Num as Num
import {-# SOURCE #-} qualified Builtin.Ord as Ord
import {-# SOURCE #-} qualified Builtin.Ordering as Ordering
import {-# SOURCE #-} qualified Builtin.IO as IO
import {-# SOURCE #-} qualified Builtin.Pointer as Pointer
import {-# SOURCE #-} qualified Builtin.Ptr as Ptr
import {-# SOURCE #-} qualified Builtin.FunPtr as FunPtr
import {-# SOURCE #-} qualified Builtin.Int8 as Int8
import {-# SOURCE #-} qualified Builtin.Int16 as Int16
import {-# SOURCE #-} qualified Builtin.Int32 as Int32
import {-# SOURCE #-} qualified Builtin.Int64 as Int64
import {-# SOURCE #-} qualified Builtin.Word as Word
import {-# SOURCE #-} qualified Builtin.Word8 as Word8
import {-# SOURCE #-} qualified Builtin.Word16 as Word16
import {-# SOURCE #-} qualified Builtin.Word32 as Word32
import {-# SOURCE #-} qualified Builtin.Word64 as Word64
import {-# SOURCE #-} qualified Builtin.Ratio as Ratio
import {-# SOURCE #-} qualified Builtin.Read as Read
import {-# SOURCE #-} qualified Builtin.Real as Real
import {-# SOURCE #-} qualified Builtin.RealFloat as RealFloat
import {-# SOURCE #-} qualified Builtin.RealFrac as RealFrac
import {-# SOURCE #-} qualified Builtin.Semigroup as Semigroup
import {-# SOURCE #-} qualified Builtin.Show as Show
import {-# SOURCE #-} qualified Builtin.Traversable as Traversable
import Data.Functor.Identity (Identity (..))
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (pack)
import qualified Semantic.Index.Term2 as Term2
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Index.Type3 as Type3
import Semantic.Resolve.Binding.Term (Selector (Normal))
import qualified Semantic.Resolve.Binding.Term as Term
import qualified Semantic.Resolve.Binding.Type as Type
import Semantic.Resolve.Bindings (Bindings (..), BindingsF (..))
import Syntax.Lexer (constructorIdentifier, operatorType, variableIdentifier)
import qualified Syntax.Position as Position
import Syntax.Tree.Fixity (Associativity (..), Fixity (..))
import Syntax.Variable (ConstructorIdentifier, Variable (..))
import Prelude hiding
  ( Applicative (..),
    Either (..),
    Enum (..),
    Fractional (..),
    Functor (..),
    Integral (..),
    Monad (..),
    MonadFail (..),
    Num (..),
    Ord (..),
    Real (..),
  )

builtinType :: [Char] -> Type3.Index scope -> (ConstructorIdentifier, Type.Binding scope)
builtinType name = builtinNamed (constructorIdentifier $ pack name) Fixity {associativity = Left, precedence = 9}

-- |
-- A builtin type operator, with its fixity.
builtinOperator :: [Char] -> Fixity -> Type3.Index scope -> (ConstructorIdentifier, Type.Binding scope)
builtinOperator name = builtinNamed (operatorType $ pack name)

builtinNamed :: ConstructorIdentifier -> Fixity -> Type3.Index scope -> (ConstructorIdentifier, Type.Binding scope)
builtinNamed name fixity index = (name, binding)
  where
    binding =
      Type.Header
        { position = Position.internal,
          constructors = Set.empty,
          fields = Set.empty
        }
        Type.:@ Identity
          Type.Binding
            { index,
              methods = Map.empty,
              fixity
            }

builtin :: Bindings () scope
builtin =
  mconcat
    [ baseline,
      Applicative.bindings,
      Bool.bindings,
      Bounded.bindings,
      Enum.bindings,
      Eq.bindings,
      Floating.bindings,
      Foldable.bindings,
      Fractional.bindings,
      Functor.bindings,
      Integral.bindings,
      IO.bindings,
      Ptr.bindings,
      Pointer.bindings,
      FunPtr.bindings,
      Int8.bindings,
      Int16.bindings,
      Int32.bindings,
      Int64.bindings,
      Word.bindings,
      Word8.bindings,
      Word16.bindings,
      Word32.bindings,
      Word64.bindings,
      Ix.bindings,
      List.bindings,
      Monad.bindings,
      Monoid.bindings,
      MonadFail.bindings,
      NonEmpty.bindings,
      Num.bindings,
      Ord.bindings,
      Ordering.bindings,
      Ratio.bindings,
      Read.bindings,
      Real.bindings,
      RealFloat.bindings,
      RealFrac.bindings,
      Semigroup.bindings,
      Show.bindings,
      Traversable.bindings
    ]
  where
    baseline =
      Bindings
        { terms =
            Map.fromListWith
              undefined
              [ ( VariableIdentifier $ variableIdentifier $ pack "runST",
                  Position.internal
                    Term.:@ Identity
                      Term.Binding
                        { fixity = Fixity {associativity = Left, precedence = 9},
                          index = Term2.RunST,
                          selector = Normal
                        }
                )
              ],
          constructors =
            Map.empty,
          types =
            Map.fromListWith
              undefined
              [ builtinType "Char" $ Type3.Index Type2.Char,
                builtinType "Type" Type3.Type,
                builtinType "Constraint" Type3.Constraint,
                builtinType "TYPE" Type3.Represented,
                builtinType "Representation" Type3.Representation,
                builtinType "Boxed" $ Type3.Index Type2.Boxed,
                builtinType "RawInt" $ Type3.Index Type2.RawInt,
                builtinType "RawDouble" $ Type3.Index Type2.RawDouble,
                builtinType "NoFields" $ Type3.Index Type2.NoFields,
                builtinType "Fields" $ Type3.Index Type2.Fields,
                builtinType "Small" Type3.Small,
                builtinType "Large" Type3.Large,
                builtinType "Universe" Type3.Universe,
                builtinType "ST" $ Type3.Index Type2.ST,
                builtinType "RealWorld" $ Type3.Index Type2.RealWorld,
                builtinType "Integer" $ Type3.Index Type2.Integer,
                builtinType "Int" $ Type3.Index Type2.Int,
                builtinType "Float" $ Type3.Index Type2.Float,
                builtinType "Double" $ Type3.Index Type2.Double,
                builtinType "Int#" $ Type3.Index Type2.UnboxedInt,
                builtinType "Double#" $ Type3.Index Type2.UnboxedDouble,
                builtinType "Lazy" $ Type3.Index Type2.Lazy,
                builtinType "Strict" $ Type3.Index Type2.Strict,
                builtinType "Every" $ Type3.Index Type2.Every,
                -- As (||) and (&&) are.
                builtinOperator "\\/" Fixity {associativity = Right, precedence = 2} $ Type3.Index Type2.RegionJoin,
                builtinOperator "/\\" Fixity {associativity = Right, precedence = 3} $ Type3.Index Type2.RegionMeet,
                -- Exclusive or is the sum of the Boolean ring, and sits with
                -- or.
                builtinOperator "<+>" Fixity {associativity = Right, precedence = 2} $ Type3.Index Type2.RegionXor,
                builtinType "Not" $ Type3.Index Type2.RegionNot,
                builtinType "Nowhere" $ Type3.Index Type2.RegionNone,
                builtinType "Everywhere" $ Type3.Index Type2.RegionAll,
                builtinType "Levity" Type3.Levity,
                builtinType "Multiplicity" Type3.Multiplicity,
                builtinType "Region" Type3.Region,
                builtinType "One" $ Type3.Index Type2.MultiplicityOne,
                builtinType "Many" $ Type3.Index Type2.MultiplicityMany,
                builtinType "MultMul" $ Type3.Index Type2.MultiplicityJoin,
                builtinType "MultMin" $ Type3.Index Type2.MultiplicityMeet,
                builtinType "MultXor" $ Type3.Index Type2.MultiplicityXor,
                builtinType "MultNot" $ Type3.Index Type2.MultiplicityNot
              ],
          stability = ()
        }
