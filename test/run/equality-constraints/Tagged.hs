module Tagged where

data Tagged tag a = Tagged a

-- The tag of what is given and what is made are the same.
retag :: (tag ~ tag') => Tagged tag a -> Tagged tag' a
retag (Tagged a) = Tagged a

untag :: (tag ~ Int) => Tagged tag a -> a
untag (Tagged a) = a
