module Options (Option (..)) where

-- A type whose constructor is named as Prelude's Just is.
data Option = Just Char | None
