module Components.ALU (spec) where

import Data.Bits
import Foreign (fromBool)

import Test.Hspec
import Test.QuickCheck hiding ((.&.))

import Misc.Generators

import Flisp.Data.Bit
import Flisp.Data.Bit.Operations qualified as Bit
import Flisp.Data.BitSeq
import Flisp.Data.BitSeq.Operations qualified as Bits
import Flisp.Data.Byte
import Flisp.Data.Nibble
import Flisp.Data.Status
import Flisp.ALU

spec :: Spec
spec = context "ALU" $ do
  context "Function <f3><f2><f1><f0>" $ do
    testFunction 0 $ alwaysResult 0x00 0b0100
    testFunction 1 $ alwaysResult 0xfd 0b1000
    testFunction 2 $ alwaysResult 0xfe 0b1000
    testFunction 3 $ alwaysResult 0xff 0b1000
    testFunction 4 $
      let
        pu _ e _ u _ = u `shouldBe` e
        pf _ _ _ u f = f `shouldBe` testNZ u 0 0
      in resultAccordingTo "E" (pu, pf)
    testFunction 5 $
      let
        pu d _ c u _ = u `shouldBe` (fst $ Bits.add (complement d) 0 c)
        pf d _ _ u f = f `shouldBe` testNZ u v c
          where
            c = fromBool $ d /= 0b0
            v = fromBool $ d == 0b10000000
      in resultAccordingTo "D_1k + C_in" (pu, pf)
    testFunction 6 $
      let
        pu d e _ u _ = u `shouldBe` d .|. e
        pf _ _ _ u f = f `shouldBe` testNZ u 0 0
      in resultAccordingTo "D .|. E" (pu, pf)
    testFunction 7 $
      let
        pu d e _ u _ = u `shouldBe` d .&. e
        pf _ _ _ u f = f `shouldBe` testNZ u 0 0
      in resultAccordingTo "D .&. E" (pu, pf)
    testFunction 8 $
      let
        pu d e _ u _ = u `shouldBe` d .^. e
        pf _ _ _ u f = f `shouldBe` testNZ u 0 0
      in resultAccordingTo "D .^. E" (pu, pf)
    testFunction 9 $
      let
        pu d _ c u _ = u `shouldBe` (fst $ Bits.add d 0 c)
        pf d _ c u f = f `shouldBe` testNZV u d 0 (snd $ Bits.add d 0 c)
      in resultAccordingTo "D + C_in" (pu, pf)
    testFunction 10 $
      let
        pu d _ _ u _ = u `shouldBe` (fst $ Bits.add d 0xff 0)
        pf d _ _ u f = f `shouldBe` testNZV u d 0xff (snd $ Bits.add d 0xff 0)
      in resultAccordingTo "D + 0xFF" (pu, pf)
    testFunction 11 $
      let
        pu d e c u _ = u `shouldBe` (fst $ Bits.add d e c)
        pf d e c u f = f `shouldBe` testNZV u d e (snd $ Bits.add d e c)
      in resultAccordingTo "D + E + C_in" (pu, pf)
    testFunction 12 $
      let
        pu d e c u _ = u `shouldBe` (fst $ Bits.add d (complement e) c)
        pf d e c u f = f `shouldBe` invertC (testNZV u d (complement e) (snd $ Bits.add d (complement e) c))
      in resultAccordingTo "D + E_1k + C_in" (pu, pf)
    testFunction 13 $
      let
        pu d _ c u _ = u `shouldBe` fst (c `Bits.shiftInL` d)
        pf d _ c u f = f `shouldBe` testNZ u v c'
          where
            v = (bitAt 7 d) |+| (bitAt 6 d)
            c' = snd $ c `Bits.shiftInL` d
      in resultAccordingTo "D << 1(C_in)" (pu, pf)
    testFunction 14 $
      let
        pu d _ c u _ = u `shouldBe` fst (c `Bits.shiftInR` d)
        pf d _ c u f = f `shouldBe` testNZ u v c'
          where
            v = c |+| (bitAt 7 d)
            c' = snd $ c `Bits.shiftInR` d
      in resultAccordingTo "(C_in)D >> 1" (pu, pf)
    testFunction 15 $
      let
        pu d _ _ u _ = u `shouldBe` fst ((bitAt 7 d) `Bits.shiftInR` d)
        pf d _ _ u f = f `shouldBe` testNZ u v c'
          where
            v = 0
            c' = snd $ (bitAt 7 d) `Bits.shiftInR` d
      in resultAccordingTo "(d_7)D >> 1" (pu, pf)

-- Helpers

testFunction :: Nibble -> (Nibble -> Spec) -> Spec
testFunction fun s = context (show fun) $ s fun

testStatus :: Status Expectation -> Expectation
testStatus (Level b) = b
testStatus _ = return ()

testN :: Byte -> Bit
testN (Byte { b7 }) = b7

testZ :: Byte -> Bit
testZ = Bit.not . (Bits.foldr (+) 0)

testNZ :: Byte -> Bit -> Bit -> Nibble
testNZ u v c = Nibble c v (testZ u) (testN u)

testNZV :: Byte -> Byte -> Byte -> Bit -> Nibble
testNZV u d e c8 = testNZ u (v (ba u) (ba d) (ba e)) c8
  where
    ba = bitAt 7
    v u7 d7 e7 = ((Bit.not u7) * d7 * e7) + (u7 * (Bit.not d7) * (Bit.not e7))

invertC :: Nibble -> Nibble
invertC (Nibble c v z n) = Nibble (Bit.not c) v z n

alwaysResult :: Byte -> Nibble -> Nibble -> Spec
alwaysResult u f fun =
  let
    pu _ _ _ u' _ = u' `shouldBe` u
    pf _ _ _ _ f' = f' `shouldBe` f
  in resultAccordingTo (show u) (pu, pf) fun

type ALUTest = Byte -> Byte -> Bit -> Byte -> Nibble -> Expectation

resultAccordingTo :: String -> (ALUTest, ALUTest) -> Nibble -> Spec
resultAccordingTo result (pu,pf) fun =
  let
    go str p = it str $ property $ \d e c -> testStatus $ do
      (u,f) <- alu fun d e c
      d' <- d
      e' <- e
      c' <- c
      return $ p d' e' c' u f
  in do
    go ("Returns " ++ result) pu
    go "Flags correclty" pf

-- Generators

instance Arbitrary (Status Bit) where
  arbitrary = genStatusBit

instance Arbitrary (Status Byte) where
  arbitrary = genStatusByte
