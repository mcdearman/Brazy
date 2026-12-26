-- Record syntax follows the rule positional arguments do: a strict field
-- needs a value form.
module StrictRecordNotValue where

data R = R {r :: !Int, q :: Int}

t :: !R
t = R {q = 2, r = length []}
