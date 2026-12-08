module Flisp.Data.Bit.Operations where

import {-# SOURCE #-} Flisp.Data.Bit.Type

import Prelude hiding (not, and, or)

type BitBinaryOp = Bit -> Bit -> Bit
type BitUnaryOp  = Bit -> Bit

infixl 7 `and`
and :: BitBinaryOp
and One One = One
and _   _   = Zero

infixl 6 `or`
or :: BitBinaryOp
or Zero Zero = Zero
or _    _    = One

not :: BitUnaryOp
not Zero = One
not One  = Zero

infixl 7 `nand`
nand :: BitBinaryOp
nand x y= not $ and x y

infixl 6 `nor`
nor :: BitBinaryOp
nor x y = not $ or x y

infixl 6 `xor`
xor :: BitBinaryOp
xor x y = not x `and` y `or` x `and` not y

infixl 6 `xnor`
xnor :: BitBinaryOp
xnor x y = not $ xor x y

type Carry = Bit
-- | Full adder
-- Takes carry x y
-- Returns (result, carry)
add :: Bit -> Bit -> Carry -> (Bit, Carry)
add x y c = (xXory `xor` c, x `and` y `or` (c `and` xXory))
  where
    xXory = x `xor` y
