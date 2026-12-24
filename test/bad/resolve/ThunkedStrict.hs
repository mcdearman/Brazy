module ThunkedStrict where

-- A field held in a thunk cannot also be held strictly.
newtype Bad = Bad (~(!Int))
