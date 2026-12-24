module StrictNotValue where
data S = S !Int
t :: !S
t = S (length [])
