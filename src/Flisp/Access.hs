module Flisp.Access
(
  Register(..)
) where

data Register = A | T | X | Y | PC | SP | TA | R | CC | I
  deriving (Show, Eq, Bounded, Enum)
