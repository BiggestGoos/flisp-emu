module Data.Bit (spec) where

import Prelude hiding (and, or, not)

import Foreign.Marshal.Utils (fromBool, toBool)
import Control.Monad (forM_)

import Test.Hspec
import Test.QuickCheck
import Test.HUnit

import Flisp.Data.Bit
import qualified Flisp.Data.Bit.Operations as Op

spec :: Spec
spec = context "Bit" $ do
  specOp
  specArithmetic
  specLaws
  specMisc

-- Operators

specOp :: Spec
specOp = context "Operators" $ do
  specOpAnd
  specOpOr
  specOpNot
  specOpNand
  specOpNor
  specOpXor
  specOpXnor

specOpAnd, specOpOr, specOpNot, specOpNand,
  specOpNor, specOpXor, specOpXnor :: Spec

specOpAnd = context "And" $ do
  testBinTable Op.and [0,0,0,1]
  testCommutative and
  testAssociative and

specOpOr = context "Or" $ do
  testBinTable Op.or [0,1,1,1]
  testCommutative or
  testAssociative or

specOpNot = context "Not" $ do
  testUnTable Op.not [1,0]

specOpNand = context "Nand" $ do
  testBinTable Op.nand [1,1,1,0]
  testCommutative nand
  it "is negated and" $ forM_ inputsExpr2 $ \(x,y) -> testExpressions
    [ not (x `and` y)
    , x `nand` y
    ]

specOpNor = context "Nor" $ do
  testBinTable Op.nor [1,0,0,0]
  testCommutative nor
  it "is negated or" $ forM_ inputsExpr2 $ \(x,y) -> testExpressions
    [ not (x `or` y)
    , x `nor` y
    ]

specOpXor = context "Xor" $ do
  testBinTable Op.xor [0,1,1,0]
  testCommutative xor
  testAssociative xor

specOpXnor = context "Xnor" $ do
  testBinTable Op.xnor [1,0,0,1]
  testCommutative xnor
  testAssociative xnor
  it "is negated xor" $ forM_ inputsExpr2 $ \(x,y) -> testExpressions
    [ not (x `xor` y)
    , x `xnor` y
    ]

-- Arithmetic

specArithmetic :: Spec
specArithmetic = context "Arithmetic" $ do
  context "Full addition" $ do
    testTable inputs3 (\(x,y,c) -> Op.add x y c)
      [ (0,0)
      , (1,0)
      , (1,0)
      , (0,1)
      , (1,0)
      , (0,1)
      , (0,1)
      , (1,1)
      ]

-- Laws

specLaws :: Spec
specLaws = context "Laws" $ do
  context "Monotone" $ do
    context "Distributivity" $ do
      it "and over or" $ forM_ inputsExpr3 $ \(x,y,z) -> testExpressions
        [ x `and` (y `or` z)
        , (x `and` y) `or` (x `and` z)
        ]
      it "or over and" $ forM_ inputsExpr3 $ \(x,y,z) -> testExpressions
        [ x `or` (y `and` z)
        , (x `or` y) `and` (x `or` z)
        ]
    context "Annihilation" $ do
      it "and" $ forM_ inputsExpr1 $ \x -> testExpressions
        [ 0
        , x `and` 0
        ]
      it "or" $ forM_ inputsExpr1 $ \x -> testExpressions
        [ 1
        , x `or` 1
        ]
    context "Identity" $ do
      it "and" $ forM_ inputsExpr1 $ \x -> testExpressions
        [ x
        , x `and` 1
        ]
      it "or" $ forM_ inputsExpr1 $ \x -> testExpressions
        [ x
        , x `or` 0
        ]
    context "Idempotence" $ do
      it "and" $ forM_ inputsExpr1 $ \x -> testExpressions
        [ x
        , x `and` x
        ]
      it "or" $ forM_ inputsExpr1 $ \x -> testExpressions
        [ x
        , x `or` x
        ]
    context "Absorption" $ do
      it "1" $ forM_ inputsExpr2 $ \(x,y) -> testExpressions
        [ x
        , x `and` (x `or` y)
        ]
      it "2" $ forM_ inputsExpr2 $ \(x,y) -> testExpressions
        [ x
        , x `or` (x `and` y)
        ]
  context "Nonmonotone" $ do
    context "Complementation" $ do
      it "contradiction" $ forM_ inputsExpr1 $ \x -> testExpressions
        [ 0
        , x `and` (not x)
        ]
      it "tautology" $ forM_ inputsExpr1 $ \x -> testExpressions
        [ 1
        , x `or` (not x)
        ]
    it "Double negation" $ forM_ inputsExpr1 $ \x -> testExpressions
      [ x
      , not (not x)
      ]
    context "De Morgan" $ do
      it "1" $ forM_ inputsExpr2 $ \(x,y) -> testExpressions
        [ (not x) `and` (not y)
        , not (x `or` y)
        ]
      it "2" $ forM_ inputsExpr2 $ \(x,y) -> testExpressions
        [ (not x) `or` (not y)
        , not (x `and` y)
        ]

-- Misc

specMisc :: Spec
specMisc = context "Misc" $ do
  context "Show" $ do
    it "0" $ (show Zero) `shouldBe` "0"
    it "1" $ (show One) `shouldBe` "1"
  context "Eq" $
    testTable inputs2 (uncurry (==)) [True, False, False, True]
  context "Ord" $
    testTable inputs2 (uncurry compare) [EQ, LT, GT, EQ]
  context "Bool conversion" $ do
    context "from" $ do
      testTable [False, True] fromBool inputs1
    context "to" $ do
      testTable inputs1 toBool [False, True]
  context "Integer conversion" $ do
    context "from" $ do
      it "0 = 0" $ fromInteger 0 == Zero
      it "not 0 = 1" $ property $ \(NonZero x) -> fromInteger x == One

-- Helpers

type UnOp = Bit -> Bit
type BinOp = Bit -> Bit -> Bit

inputs1 :: [Bit]
inputs1 = [0,1]

inputs2 :: [(Bit, Bit)]
inputs2 = [(x, y) | x <- [0,1], y <- [0,1]]

inputs3 :: [(Bit, Bit, Bit)]
inputs3 = [(x, y, z) | x <- [0,1], y <- [0,1], z <- [0,1]]

testTable :: (Show a, Eq b, Show b) => [a] -> (a -> b) -> [b] -> Spec
testTable inputs op outputs
  | length inputs /= length outputs =
      error "Mismatch in number of inputs and outputs when testing tables!"
  | otherwise = context "table" $ forM_ (zip inputs outputs) $
  \(input, expected) ->
    it (show input ++ " -> " ++ show expected) $
      op input `shouldBe` expected

testUnTable :: UnOp -> [Bit] -> Spec
testUnTable = testTable inputs1

testBinTable :: BinOp -> [Bit] -> Spec
testBinTable op = testTable inputs2 (uncurry op)

testCommutative, testAssociative :: (Expr -> Expr -> Expr) -> Spec

testCommutative op = it "is commutative" $ forM_ inputsExpr2 $ \(x,y) ->
  testExpressions
    [ x `op` y
    , y `op` x
    ]

testAssociative op = it "is associative" $ forM_ inputsExpr3 $ \(x,y,z) ->
  testExpressions
  [ (x `op` y) `op` z
  , x `op` (y `op` z)
  ]

--- Expressions

data UnaryOp = Not

realUnOp :: UnaryOp -> Op.BitUnaryOp
realUnOp op = case op of
  Not -> Op.not

instance Show UnaryOp where
  show op = case op of
    Not -> "not"

data BinaryOp =
    And
  | Or
  | Nand
  | Nor
  | Xor
  | Xnor

realBinOp :: BinaryOp -> Op.BitBinaryOp
realBinOp op = case op of
  And  -> Op.and
  Or   -> Op.or
  Nand -> Op.nand
  Nor  -> Op.nor
  Xor  -> Op.xor
  Xnor -> Op.xnor

instance Show BinaryOp where
  show op = case op of
    And  -> "and"
    Or   -> "or"
    Nand -> "nand"
    Nor  -> "nor"
    Xor  -> "xor"
    Xnor -> "xnor"

data Expr =
    Lit Bit
  | UnExpr UnaryOp Expr
  | BinExpr BinaryOp Expr Expr

instance Show Expr where
  show expr = case expr of
    (Lit b)          -> show b
    (UnExpr op x)    -> show op ++ " " ++ show x
    (BinExpr op l r) -> "(" ++ show l ++ " " ++ show op ++ " " ++ show r ++ ")"

instance Num Expr where
  fromInteger int = Lit bit
    where
      bit = fromInteger int :: Bit

  (+) = undefined
  (-) = undefined
  (*) = undefined
  abs = undefined
  signum = undefined

evaluate :: Expr -> Bit
evaluate expr = case expr of
  (Lit b)          -> b
  (UnExpr op x)    -> (realUnOp op) $ evaluate x
  (BinExpr op l r) -> (realBinOp op) (evaluate l) (evaluate r)

not :: Expr -> Expr
not = UnExpr Not

and, or, nand, nor, xor, xnor :: Expr -> Expr -> Expr
and  = BinExpr And
or   = BinExpr Or
nand = BinExpr Nand
nor  = BinExpr Nor
xor  = BinExpr Xor
xnor = BinExpr Xnor

testExpressions :: [Expr] -> Expectation
testExpressions [] = pure ()
testExpressions (x:xs) = forM_ xs $ \x' ->
  assertEqual (msg x x') (evaluate x) (evaluate x')
    where
      msg y y' = " left: " ++ show y ++ "\nright: " ++ show y'

inputsExpr1 :: [Expr]
inputsExpr1 = map Lit inputs1

inputsExpr2 :: [(Expr, Expr)]
inputsExpr2 = map (\(x,y) -> (Lit x, Lit y)) inputs2

inputsExpr3 :: [(Expr, Expr, Expr)]
inputsExpr3 = map (\(x,y,z) -> (Lit x, Lit y, Lit z)) inputs3
