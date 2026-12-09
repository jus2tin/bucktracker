module ConfigSpec (spec) where

import Config (parsePort, parseSqlTraceMs, validateDbPath)
import Test.Hspec

spec :: Spec
spec = do
  describe "parseSqlTraceMs" $ do
    it "accepts an ordinary positive millisecond threshold" $
      parseSqlTraceMs "5" `shouldBe` Right 5

    it "accepts the boundary 1" $
      parseSqlTraceMs "1" `shouldBe` Right 1

    it "rejects 0" $
      parseSqlTraceMs "0" `shouldSatisfy` isLeft

    it "rejects a negative threshold" $
      parseSqlTraceMs "-5" `shouldSatisfy` isLeft

    it "rejects non-numeric input" $
      parseSqlTraceMs "abc" `shouldSatisfy` isLeft

    it "rejects a non-integer (fractional) threshold" $
      parseSqlTraceMs "1.5" `shouldSatisfy` isLeft

    it "AUDIT-36: rejects a hex literal" $
      parseSqlTraceMs "0x1F90" `shouldSatisfy` isLeft

    it "AUDIT-36: rejects a parenthesized literal" $
      parseSqlTraceMs "(8080)" `shouldSatisfy` isLeft

    it "AUDIT-36: rejects a value that would overflow Int64 modulo 2^64 back into range" $
      parseSqlTraceMs "18446744073709559696" `shouldSatisfy` isLeft

  describe "parsePort" $ do
    it "accepts the boundaries 1 and 65535" $ do
      parsePort "1" `shouldBe` Right 1
      parsePort "65535" `shouldBe` Right 65535

    it "accepts an ordinary port" $
      parsePort "8080" `shouldBe` Right 8080

    it "rejects 0 and negative ports" $ do
      parsePort "0" `shouldSatisfy` isLeft
      parsePort "-1" `shouldSatisfy` isLeft

    it "rejects a port above 65535" $
      parsePort "65536" `shouldSatisfy` isLeft

    it "AUDIT-36: rejects a hex literal that readEither would have accepted as 8080" $
      parsePort "0x1F90" `shouldSatisfy` isLeft

    it "AUDIT-36: rejects a parenthesized literal that readEither would have accepted as 8080" $
      parsePort "(8080)" `shouldSatisfy` isLeft

    it "AUDIT-36: rejects 2^64 + 8080, which readEither silently wraps to 8080" $
      parsePort "18446744073709559696" `shouldSatisfy` isLeft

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
