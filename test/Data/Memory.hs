module Data.Memory (spec) where

import Test.Hspec
import Test.QuickCheck

import Misc.Generators

import Flisp.Data.Byte
import Flisp.Data.Status
import Flisp.Data.Memory (Memory, Address)
import Flisp.Data.Memory qualified as Mem

spec :: Spec
spec = context "Memory" $ do
  it "Flashing with empty list gives a totally floating memory" $
    Mem.flash [] `shouldSatisfy` \m ->
      all (\a -> isFloating $ Mem.read m a 1) allAddresses
  it "Flashing with a list shorter 256 yields memory with floating values at the correct places"
    $ property $ forAll byteListGen1 $ \bytes -> Mem.flash bytes `shouldSatisfy` \m ->
      let (lower, higher) = splitAddressesOfList bytes
       in allAreIn m isLevel lower && allAreIn m isFloating higher
  it "Flashed memory should have the same data at the same place"
    $ property $ forAll genMemoryBytes $ \bytes -> Mem.flash bytes `shouldSatisfy` \m ->
      let readData = fst $ splitAt (length bytes) $ map (\a -> Mem.read m a 1) (addressesToLength bytes)
       in length bytes == length readData && and (zipWith compareStatus readData bytes)
  it "Can flash memory with more than 256 bytes" $ property $ forAll byteListGen2 $ \bytes ->
    seq (Mem.flash bytes) True
  it "Data at some address is always the input value after writing with a gate bit of one" $ property $ \m a b ->
    Mem.read (Mem.write m a b 1) a 1 `shouldBe` b
  it "Reading with gate bit zero is always floating" $ property $ \m a ->
    Mem.read m a 0 `shouldBe` Floating
  it "Data at some address is always the input value after setting it" $ property $ \m a b ->
    Mem.read (Mem.set m a b) a 1 `shouldBe` pure b
  it "Data at some address never changes when writing with a gate bit of zero" $ property $ \m a b ->
    Mem.read (Mem.write m a b 0) a 1 `shouldBe` Mem.read m a 1

-- Helpers

compareStatus :: Eq a => Status a -> a -> Bool
compareStatus Floating  _ = False
compareStatus Conflict  _ = False
compareStatus (Level s) x = s == x

allAddresses :: [Address]
allAddresses = [0..255]

addressesTo :: Address -> [Address]
addressesTo a = [0..a]

addressesFrom :: Address -> [Address]
addressesFrom a = [a..255]

addressesToLength :: [a] -> [Address]
addressesToLength = addressesTo . toEnum . (+(-1)) . length

addressesFromLength :: [a] -> [Address]
addressesFromLength = addressesFrom . toEnum . length

splitAddressesOfList :: [a] -> ([Address], [Address])
splitAddressesOfList l = (addressesToLength l, addressesFromLength l)

allAreIn :: Memory -> (Status Byte -> Bool) -> [Address] -> Bool
allAreIn m p a = all (\a' -> p $ Mem.read m a' 1) a

-- Generators
vectorOfBytes :: Int -> Gen [Byte]
vectorOfBytes = flip vectorOf $ genByte

byteListGen1 :: Gen [Byte]
byteListGen1 = choose (1,128) >>= vectorOfBytes

byteListGen2 :: Gen [Byte]
byteListGen2 = vectorOfBytes 257

instance Arbitrary Byte where
  arbitrary = genByte

instance Arbitrary (Status Byte) where
  arbitrary = genStatusByte

instance Arbitrary Memory where
  arbitrary = genMemory
