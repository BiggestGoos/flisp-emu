
import Test.Hspec

import qualified Data.Bit as Bit

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "Types" $ do
    Bit.spec
