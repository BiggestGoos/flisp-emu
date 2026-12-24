
import Test.Hspec

import qualified Data.Bit as Bit
import qualified Data.Byte as Byte
import qualified Data.Status as Status
import qualified Data.Register as Register
import qualified Data.Memory as Memory

import qualified Components.ALU as ALU

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "Types" $ do
    Bit.spec
    Byte.spec
    Status.spec
    Register.spec
    Memory.spec
  describe "Components" $ do
    ALU.spec
