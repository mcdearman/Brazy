module Debug.Trace where

import Data.Text (pack)
import Hazy (traceText)

-- | Say something, to the error output, as the value is worked out.
trace :: String -> a -> a
trace = traceText . pack

traceId :: String -> String
traceId message = trace message message

traceShow :: (Show a) => a -> b -> b
traceShow = trace . show

traceShowId :: (Show a) => a -> a
traceShowId a = trace (show a) a

traceWith :: (a -> String) -> a -> a
traceWith f a = trace (f a) a

traceShowWith :: (Show b) => (a -> b) -> a -> a
traceShowWith f = traceWith (show . f)

-- There is no stack to say.
traceStack :: String -> a -> a
traceStack = trace

traceIO :: String -> IO ()
traceIO message = trace message (pure ())

traceM :: (Applicative f) => String -> f ()
traceM message = trace message (pure ())

traceShowM :: (Show a, Applicative f) => a -> f ()
traceShowM = traceM . show

putTraceMsg :: String -> IO ()
putTraceMsg = traceIO

-- There is no event log: what would go to it is left out, as GHC leaves it
-- out of a program that does not keep one.
traceEvent :: String -> a -> a
traceEvent _ a = a

traceEventWith :: (a -> String) -> a -> a
traceEventWith _ a = a

traceEventIO :: String -> IO ()
traceEventIO _ = pure ()

flushEventLog :: IO ()
flushEventLog = pure ()

traceMarker :: String -> a -> a
traceMarker _ a = a

traceMarkerIO :: String -> IO ()
traceMarkerIO _ = pure ()
