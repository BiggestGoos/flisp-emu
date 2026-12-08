module Flisp.Data.Bit.Type
(
  Bit(..),
  (*´),
  (+´),
  (|+|),
  (|+|´)
) where

import Flisp.Data.Bit.Operations as Op

data Bit = Zero | One deriving (Eq, Ord)

instance Show Bit where
  show Zero = "0"
  show One  = "1"

instance Num Bit where
  fromInteger 0 = Zero
  fromInteger _ = One

  (*) = Op.and
  (+) = Op.or

  negate = Op.not

  abs = id
  signum = id

infixl 7 *´
(*´) :: Op.BitBinaryOp
(*´) = Op.nand

infixl 6 +´
(+´) :: Op.BitBinaryOp
(+´) = Op.nor

infixl 6 |+|
(|+|) :: Op.BitBinaryOp
(|+|) = Op.xor

infixl 6 |+|´
(|+|´) :: Op.BitBinaryOp
(|+|´) = Op.xnor
