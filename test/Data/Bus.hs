module Data.Bus (spec) where

import Test.Hspec
import Test.QuickCheck

import Flisp.Data.Byte
import Flisp.Data.Bus

spec :: Spec
spec = context "Bus" $ do
  it "Combining one non-empty input with an empty input never short-circuits" $ property $ \x ->
    writeBus x <-> emptyBus `shouldNotBe` shortedBus
  it "Combining two non-empty inputs always short-circuit" $ property $ \x y ->
    writeBus x <-> writeBus y `shouldBe` shortedBus
  it "Combining any number of empty inputs will always be empty" $ property $ do
    n <- choose (1, 100) -- 100 should suffice
    let x = foldl1 (<->) (replicate n emptyBus)
    return $ x `shouldBe` emptyBus
  it "Combining any non-empty input with a short-circuit always short-circuits" $ property $ \x ->
    writeBus x <-> shortedBus `shouldBe` shortedBus
  it "Combining an empty input with a short-circuit always short-circuits" $ property $
    emptyBus <-> shortedBus `shouldBe` shortedBus
  it "Writing a byte will never be empty or a short-circuit" $ property $ \x ->
    writeBus x `shouldNotSatisfy` (\x' -> x' == emptyBus || x' == shortedBus)
  it "Reading an empty bus returns Nothing" $
    readBus emptyBus `shouldBe` Nothing
  it "Reading a short-circuited bus returns Nothing" $
    readBus shortedBus `shouldBe` Nothing
  it "Reading any non-empty and not short-circuited bus doesn't return Nothing" $ property $ \x ->
    (readBus . writeBus) x `shouldNotBe` Nothing

-- Generators

genByte :: Gen Byte
genByte = toEnum <$> choose (0,255)

instance Arbitrary Byte where
  arbitrary = genByte
