module SchemeParametersOff where

-- Parameters named in a signature need the extension.
f :: forall a. (Num a, x :: a). a
f = x
