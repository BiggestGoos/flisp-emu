module Flisp.Data.Status
(
  Status(..),
  (<->),
  isFloating,
  isLevel,
  isConflict
) where

-- | Two invalid states, one valid, level, state.
-- Floating: There is nothing
-- Level 'a': There is 'a'
-- Conflict: There are too many
data Status a = Floating | Level a | Conflict deriving (Eq, Show)

instance Functor Status where
  fmap f (Level a) = Level (f a)
  fmap _ Conflict = Conflict
  fmap _ Floating = Floating

instance Applicative Status where
  pure = Level

  Level f  <*> m = fmap f m
  Conflict <*> _ = Conflict
  Floating <*> _ = Floating

instance Monad Status where
  Level x  >>= k = k x
  Conflict >>= _ = Conflict
  Floating >>= _ = Floating

-- | Combines two Status values into one. Short-circuits when more
-- than one status is not Floating.
(<->) :: Status a -> Status a -> Status a
x        <-> Floating = x
Floating <-> x        = x
_        <-> _        = Conflict
infixl 9 <->

isFloating :: Status a -> Bool
isFloating Floating = True
isFloating _ = False

isLevel :: Status a -> Bool
isLevel (Level _) = True
isLevel _ = False

isConflict :: Status a -> Bool
isConflict Conflict = True
isConflict _ = False
