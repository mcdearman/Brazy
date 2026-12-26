-- A strict field that a record leaves out is bottom, which is no value.
module StrictRecordMissing where

data R = R {r :: !Int, q :: Int}

t :: !R
t = R {q = 2}
