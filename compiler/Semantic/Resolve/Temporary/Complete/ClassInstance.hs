{-# LANGUAGE_HAZY UnorderedRecords #-}
-- |
-- An instance of a class the declaration group declares, kept with the
-- class by the type it is for. An instance of a class from elsewhere, for
-- a type declared here, is a data instance instead.
module Semantic.Resolve.Temporary.Complete.ClassInstance where

import Data.Foldable (toList)
import Data.Functor.Identity (Identity)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Vector.Strict as Strict.Vector
import Error (illegalInstanceData, instanceForNonClass, regionInstance)
import qualified Semantic.Index.Type2 as Type2
import qualified Semantic.Index.Type3 as Type3
import Semantic.Layout (Normal)
import Semantic.Resolve.Context
  ( Context (..),
    (!=*~),
    (!=.*),
  )
import qualified Semantic.Resolve.Go.Instance as Real (resolve)
import Semantic.Resolve.Temporary.Complete.Method (Method (Method))
import qualified Semantic.Resolve.Temporary.Complete.Method as Method
import Semantic.Resolve.Temporary.Complete.TypeDeclaration (TypeDeclaration (TypeDeclaration))
import qualified Semantic.Resolve.Temporary.Complete.TypeDeclaration as TypeDeclaration
import Semantic.Stage (Resolve)
import qualified Semantic.Tree.Instance as Real (Instance)
import Syntax.Position (Position)
import qualified Syntax.Tree.Declaration as Syntax (Declaration (..))
import Syntax.Tree.InstanceHead (InstanceHead (Head))
import qualified Syntax.Tree.InstanceHead as InstanceHead
import Syntax.Tree.Marked (Marked (..))
import Syntax.Variable (ConstructorIdentifier, QualifiedConstructorIdentifier (..), Qualifiers (..))

data ClassInstance scope = ClassInstance
  { classPosition :: !Position,
    classIndex :: !Int,
    dataIndex :: !(Type2.Index scope),
    instancex :: Real.Instance Identity Identity Normal Resolve scope
  }

shrink :: ClassInstance scope -> Real.Instance Identity Identity Normal Resolve scope
shrink = instancex

prepare :: ClassInstance scope -> (Int, Map (Type2.Index scope) (NonEmpty.NonEmpty (ClassInstance scope)))
prepare instancex@ClassInstance {classIndex, dataIndex} =
  (classIndex, Map.singleton dataIndex (NonEmpty.singleton instancex))

resolve ::
  Context scope ->
  (ConstructorIdentifier -> Maybe (Int, TypeDeclaration scope)) ->
  Syntax.Declaration Position ->
  [ClassInstance scope]
resolve context lookup = \case
  Syntax.Instance
    { startPosition,
      prerequisites,
      className = Local :=. classx,
      instanceHead,
      instanceDefinition,
      classPosition
    }
      | Just (classIndex, TypeDeclaration {fields}) <- lookup classx ->
          let methods = case fields of
                TypeDeclaration.Methods methods -> methods
                _ -> instanceForNonClass classPosition
              memberMethods = Map.fromList $ zip [name | Method {name} <- toList methods] [0 ..]
              resolve dataIndex parameters =
                ClassInstance
                  { classIndex,
                    dataIndex,
                    classPosition,
                    instancex =
                      Real.resolve
                        context
                        startPosition
                        prerequisites
                        parameters
                        memberMethods
                        (const True)
                        instanceDefinition
                  }
              entry = case instanceHead of
                Head {startPosition, typeName, parameters}
                  | dataIndex <- context !=.* startPosition :@ typeName ->
                      resolve (boolean startPosition (Type3.toType2 (illegalInstanceData startPosition) dataIndex)) parameters
                InstanceHead.Lifted {startPosition, constructorName, parameters}
                  | index <- context !=*~ startPosition :@ constructorName ->
                      resolve (Type2.Lifted index) parameters
                InstanceHead.TupleN {count, parameters} ->
                  resolve (Type2.Tuple (count + 1)) parameters
                InstanceHead.Tuple {parameters} ->
                  resolve (Type2.Tuple (length parameters)) parameters
                InstanceHead.List0 {} ->
                  resolve Type2.List Strict.Vector.empty
                InstanceHead.List {parameter} ->
                  resolve Type2.List (Strict.Vector.singleton parameter)
                InstanceHead.List1 {parameter} ->
                  resolve Type2.List (Strict.Vector.singleton parameter)
                InstanceHead.Arrow0 {} ->
                  resolve Type2.Arrow Strict.Vector.empty
                InstanceHead.Arrow1 {parameter} ->
                  resolve Type2.Arrow (Strict.Vector.singleton parameter)
                InstanceHead.Arrow2 {parameter, parameter'} ->
                  resolve Type2.Arrow (Strict.Vector.fromList [parameter, parameter'])
                InstanceHead.Arrow {parameter, parameter'} ->
                  resolve Type2.Arrow (Strict.Vector.fromList [parameter, parameter'])
           in [entry]
  _ -> []
  where
    -- An instance is never for a region made with the operators of regions,
    -- or a multiplicity made with those of multiplicities: such a type is a
    -- Boolean expression, so its head would match a region that another
    -- head matches too, @Not s@ the empty region where @s@ is the whole
    -- one, and which instance is used would depend on how a region is
    -- written (see "Semantic.Unify.Type1").
    boolean position index
      | elem index operators = regionInstance position
      | otherwise = index
    operators =
      [ Type2.RegionJoin,
        Type2.RegionMeet,
        Type2.RegionXor,
        Type2.RegionNot,
        Type2.MultiplicityJoin,
        Type2.MultiplicityMeet,
        Type2.MultiplicityXor,
        Type2.MultiplicityNot
      ]
