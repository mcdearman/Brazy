module AnonymousEscape where

type Counter = newtype (exists s. (s, s -> Int))

-- What an existential hides cannot be let out of the match.
leak (newtype (start, _) :: Counter) = start
