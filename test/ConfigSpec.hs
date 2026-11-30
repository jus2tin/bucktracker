module ConfigSpec (spec) where

import Config (validateDbPath, validatePort)
import Test.Hspec

spec :: Spec
spec = do
  describe "validatePort" $ do
    it "accepts the boundaries 1 and 65535" $ do
      validatePort 1 `shouldBe` Right 1
      validatePort 65535 `shouldBe` Right 65535

    it "accepts an ordinary port" $
      validatePort 8080 `shouldBe` Right 8080

    it "rejects 0 and negative ports" $ do
      validatePort 0 `shouldSatisfy` isLeft
      validatePort (-1) `shouldSatisfy` isLeft

    it "rejects a port above 65535" $
      validatePort 65536 `shouldSatisfy` isLeft

  describe "validateDbPath" $ do
    it "accepts an ordinary path" $
      validateDbPath "C:\\data\\bucktracker.db" `shouldBe` Right "C:\\data\\bucktracker.db"

    it "rejects an empty path" $
      validateDbPath "" `shouldSatisfy` isLeft

    it "rejects an all-whitespace path" $
      validateDbPath "   \t  " `shouldSatisfy` isLeft

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False
