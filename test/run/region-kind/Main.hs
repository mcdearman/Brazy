-- |
-- Regions are of a kind of their own, Region. A region variable is still
-- worked out without being given a kind, in a signature or not; a kind
-- signature or a variable with its kind written can say Region; and a type
-- of the program's own may take a region, which its kind signature says
-- where nothing that the type holds does.
{-# LANGUAGE Regions #-}
module Main where

import Control.Monad.ST
import Control.Monad.ST.Region
import Data.Kind (Region, Type)
import Data.STRef
import Prelude hiding (read)

-- A counter in a region, which holds nothing of the region itself.
type Counter :: Region -> Type
newtype Counter s = Counter Int

bump :: Counter s -> ST s (Counter s)
bump (Counter n) = pure (Counter (n + 1))

-- A type whose region is that of what it holds, worked out.
newtype Cell s a = Cell (STRef s a)

-- A region variable with its kind written.
twice :: forall (s :: Region). STRef s Int -> ST s ()
twice ref = modifySTRef ref (* 2) >> modifySTRef ref (* 2)

-- An ST arrow, whose region is made of others, with no kinds written.
increment :: Pointer r Int -[r \/ s]> ()
increment p = modify p (+ 1)

main :: IO ()
main = do
  print (runST (bump (Counter 1) >>= bump >>= \(Counter n) -> pure n))
  print $ runST $ do
    ref <- newSTRef 5
    twice ref
    let cell = Cell ref
    case cell of Cell inside -> readSTRef inside
  print $ runST $ do
    p <- new 1
    region (increment p)
    increment p
    read p
  -- Inferred, with no signature: the region of the action is a variable.
  let action ref = readSTRef ref >>= writeSTRef ref . (+ 10)
  print (runST (newSTRef 1 >>= \ref -> action ref >> readSTRef ref))
