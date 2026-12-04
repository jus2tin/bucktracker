module ConfigSpec (spec) where

import Config (validateDbPath, validatePort, validateSqlTraceMs)
import Test.Hspec

spec :: Spec
spec = do
  describe "validateSqlTraceMs" $ do
    it "accepts an ordinary positive millisecond threshold" $
      validateSqlTraceMs "5" `shouldBe` Right 5

    it "accepts the boundary 1" $
      validateSqlTraceMs "1" `shouldBe` Right 1

    it "rejects 0" $
      validateSqlTraceMs "0" `shouldSatisfy` isLeft

    it "rejects a negative threshold" $
      validateSqlTraceMs "-5" `shouldSatisfy` isLeft

    it "rejects non-numeric input" $
      validateSqlTraceMs "abc" `shouldSatisfy` isLeft

    it "rejects a non-integer (fractional) threshold" $
      validateSqlTraceMs "1.5" `shouldSatisfy` isLeft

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
