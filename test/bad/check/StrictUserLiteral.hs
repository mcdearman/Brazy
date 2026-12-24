module StrictUserLiteral where
newtype N = N Integer deriving (Show)
instance Num N where
  fromInteger = N
  N a + N b = N (a + b)
  N a * N b = N (a * b)
  abs = id
  signum = id
  negate (N a) = N (negate a)
x :: !N
x = 1
