module Data.Register (spec) where

import Test.Hspec
import Test.QuickCheck

import Flisp.Data.Byte
import Flisp.Data.Status
import Flisp.Data.Register (Register)
import Flisp.Data.Register qualified as Reg

spec :: Spec
spec = context "Register" $ do
  it "Retains value after creation" $ property $ \b ->
    Reg.read (Reg.create b) 1 `shouldBe` b
  it "Always floating on read with zero as gate input" $ property $ \b ->
    Reg.read (Reg.create b) 0 `shouldBe` Floating
  it "Writing with a gate input of one always sets registers value to the input" $ property $ \r b ->
    Reg.read (Reg.write r b 1) 1 `shouldBe` b
  it "Writing with a gate input of zero never changes value" $ property $ \r b ->
    Reg.read (Reg.write r b 0) 1 `shouldBe` Reg.read r 1

-- Generators

genByte :: Gen Byte
genByte = fromInteger <$> choose (0,255)

instance Arbitrary Byte where
  arbitrary = genByte

genStatusByte :: Gen (Status Byte)
genStatusByte = oneof [pure Floating, Level <$> arbitrary, pure Conflict]

instance Arbitrary (Status Byte) where
  arbitrary = genStatusByte

genRegister :: Gen Register
genRegister =  Reg.create <$> arbitrary

instance Arbitrary Register where
  arbitrary = genRegister
