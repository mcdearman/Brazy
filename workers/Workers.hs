{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Work done side by side. It knows nothing about the compiler: a piece of
-- work is an action, and each is given a green thread of its own.
--
-- This is what the compiler that GHC builds has. A compiler made by Hazy has
-- the module of this name in @base@, which does the pieces in turn.
module Workers (sideBySide) where

import Control.Concurrent (MVar, forkIOWithUnmask, killThread, modifyMVar_, myThreadId, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, throwTo)
import Control.Exception (AsyncException (UserInterrupt), SomeException, bracket_, fromException, handle, mask, mask_, throwIO, try, uninterruptibleMask_)
import Control.Monad (unless)
import Data.Foldable (for_, traverse_)
import Data.IORef (atomicModifyIORef', atomicWriteIORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map as Map
import Data.Map (Map)
import Data.Traversable (for)
import GHC.Conc (getNumProcessors)

-- |
-- Do something that hands out work as it goes. Each piece it hands out is
-- started in a green thread of its own, and all of them are done when this
-- is.
--
-- As many pieces are at work at once as the machine has processors, and the
-- others wait. A piece is a program that is run, and more of them at once
-- would take more memory and no less time. Each is handed out with how big
-- it is, and of those that wait the biggest goes first, so that it is not
-- what everything waits for in the end.
--
-- If a piece fails, the pieces handed out after it are not begun, the ones
-- before it are, and what is thrown is the failure of the first that failed,
-- as if they had been done in turn. If handing out the work fails, that is
-- thrown, and what was begun is stopped.
--
-- While a program is run it is the program that is interrupted from the
-- keyboard, and whoever waits for it is told. Here that is the thread of a
-- piece, so it passes it on, and everything stops.
sideBySide :: ((Integer -> IO () -> IO ()) -> IO a) -> IO a
sideBySide hand = mask $ \restore -> do
  owner <- myThreadId
  room <- newMVar . Room Map.empty =<< getNumProcessors
  -- The first piece that failed, by its place, and what was handed out,
  -- the last first.
  failed <- newIORef maxBound
  handed <- newIORef []
  let start size work = mask_ $ do
        done <- newEmptyMVar
        place <- length <$> readIORef handed
        thread <- forkIOWithUnmask $ \unmask -> do
          result <- try $ unmask $ bracket_ (enter room size place) (leave room) $ do
            first <- readIORef failed
            unless (first < place) work
          case result of
            Left (_ :: SomeException) -> atomicModifyIORef' failed $ \first -> (min first place, ())
            Right () -> pure ()
          putMVar done result
          case result of
            Left failure | interrupted failure -> throwTo owner UserInterrupt
            _ -> pure ()
        modifyIORef' handed ((thread, done) :)
      -- Begin nothing more, and wait for what is at work. A program that
      -- was interrupted from the keyboard has stopped by itself.
      stop failure = uninterruptibleMask_ $ do
        atomicWriteIORef failed minBound
        started <- readIORef handed
        unless (interrupted failure) $ for_ started $ \(thread, _) -> killThread thread
        for_ started $ \(_, done) -> readMVar done
        throwIO failure
  handle stop $ do
    given <- restore (hand start)
    results <- readIORef handed >>= \started -> for (reverse started) (\(_, done) -> readMVar done)
    traverse_ (either throwIO pure) results
    pure given

-- |
-- Whether what went wrong is that someone pressed the keys that stop a
-- program.
interrupted :: SomeException -> Bool
interrupted failure = case fromException failure of
  Just UserInterrupt -> True
  _ -> False

-- |
-- Where pieces of work wait to begin: each by how big it is and then by its
-- place, with what tells it to go on, and how many more can go in at once.
data Room = Room !(Map (Integer, Int) (MVar ())) !Int

-- |
-- Wait to begin. A thread that is stopped while it waits keeps its place in
-- the line: threads are only stopped all together.
enter :: MVar Room -> Integer -> Int -> IO ()
enter room size place = do
  go <- newEmptyMVar
  modifyMVar_ room $ \(Room waiting free) ->
    if free > 0
      then Room waiting (free - 1) <$ putMVar go ()
      else pure (Room (Map.insert (size, negate place) go waiting) free)
  takeMVar go

leave :: MVar Room -> IO ()
leave room = modifyMVar_ room $ \(Room waiting free) -> case Map.maxView waiting of
  Just (go, waiting) -> Room waiting free <$ putMVar go ()
  Nothing -> pure (Room waiting (free + 1))
