module Data.Status (spec) where

import Test.Hspec
import Test.QuickCheck

import Flisp.Data.Byte
import Flisp.Data.Status

spec :: Spec
spec = context "Status" $ do
  it "Combining one level input with a floating input never conflicts" $ property $ \(x :: Int) ->
    Level x <-> Floating `shouldNotBe` Conflict
  it "Combining two level inputs always conflicts" $ property $ \(x :: Int) y ->
    Level x <-> Level y `shouldBe` Conflict
  it "Combining any number of floating inputs will always be floating" $ property $ do
    n <- choose (1, 100) -- 100 should suffice
    let x = foldl1 (<->) (replicate n Floating)
    return $ x `shouldBe` (Floating :: Status Int)
  it "Combining any level input with a conflict always conflicts" $ property $ \(x :: Int) ->
    Level x <-> Conflict `shouldBe` Conflict
  it "Combining a floating input with a conflict always conflicts" $ property $
    (Floating :: Status Byte) <-> Conflict `shouldBe` Conflict
  it "Creating a status from some value will always be level" $ property $ \(x :: Int) ->
    Level x `shouldSatisfy` isLevel
