
import Test.Hspec

import qualified Data.Bit as Bit
import qualified Data.Byte as Byte
import qualified Data.Bus as Bus

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "Types" $ do
    Bit.spec
    Byte.spec
    Bus.spec
