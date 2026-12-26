module StrictForLazy where

constant :: !Int -> Int
constant _ = 1

useLazy :: (Int -> Int) -> Int
useLazy f = f 0

x :: Int
x = useLazy constant
