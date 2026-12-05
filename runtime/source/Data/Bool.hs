module Data.Bool
  ( Bool (..),
    (&&),
    (||),
    not,
    otherwise,
    bool,
  )
where

import Prelude

bool :: a -> a -> Bool -> a
bool f _ False = f
bool _ t True = t
