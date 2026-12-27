module SchemeParametersOffArgument where

-- A scheme that names parameters needs the extension, here too.
twice :: ((x :: Int, y :: Int). Int) -> Int
twice g = g 1 2
