module Data.Byte (spec) where

import Data.Word (Word8)
import Data.Bits

import Test.Hspec
import Test.QuickCheck

import Misc.Generators

import Flisp.Data.Byte
import Flisp.Data.BitSeq.Operations qualified as Bits
import Flisp.Data.Bit

spec :: Spec
spec = context "Byte" $ do
  context "Basic properties" $ do
    it "Has 8 bits" $ (finiteBitSize (undefined :: Byte)) `shouldBe` 8
    it "Has 256 different values" $ length (uniqueValues allBytes) `shouldBe` 256
  context "Arithemtic properties" $ do
    it "Addition commutes" $ property testCommutative
    it "Addition associative" $ property testAssociative
  context "Comparison to Word8" $ do
    it "Same result on addition" $ property $ \(x :: Word8) (y :: Word8) ->
      fst (Bits.add (toByte x) (toByte y) 0) `shouldBe` toByte (x + y)
    it "Same result on subtraction" $ property $ \(x :: Word8) (y :: Word8) ->
      fst (Bits.add (toByte x) (complement $ toByte y) 1) `shouldBe` toByte (x - y)

-- Generators

instance Arbitrary Bit where
  arbitrary = genBit

instance Arbitrary Byte where
  arbitrary = genByte

-- Helpers

uniqueValues :: Eq a => [a] -> [a]
uniqueValues = foldr (\x acc -> if elem x acc then acc else x:acc) []

testCommutative :: Byte -> Byte -> Bool
testCommutative x y = x + y == y + x

testAssociative :: Byte -> Byte -> Byte -> Bool
testAssociative x y z = (x + y) + z == x + (y + z)

instance Bounded Bit where
  minBound = Zero
  maxBound = One

instance Enum Bit where
  toEnum 0 = Zero
  toEnum _ = One
  fromEnum Zero = 0
  fromEnum One = 1

allBytes :: [Byte]
allBytes = [minBound .. maxBound]

toByte :: Word8 -> Byte
toByte = toEnum . fromEnum
