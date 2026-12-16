module ConfigSpec (spec) where

import Cli (BackupDest (DefaultBackupDest), Cmd (..), CmdAction (..), McpWriteMode (McpReadOnly), resolveConfig)
import Config (Config (..), ConfigError (..), PartialConfig (..), parseEnvConfig, parsePort, parseSqlTraceMs, validateDbPath)
import Control.Monad (forM_)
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

  describe "parseEnvConfig (AUDIT-42)" $ do
    it "leaves every field Nothing when nothing is set" $
      parseEnvConfig [] `shouldBe` Right (PartialConfig {dbPath = Nothing, port = Nothing, sqlTraceMs = Nothing})

    it "reads all three variables, ignoring unrelated ones" $
      parseEnvConfig [("PATH", "x"), ("BUCKTRACKER_PORT", "9090"), ("BUCKTRACKER_DB_PATH", "/tmp/x.db"), ("BUCKTRACKER_SQL_TRACE_MS", "5")]
        `shouldBe` Right (PartialConfig {dbPath = Just "/tmp/x.db", port = Just 9090, sqlTraceMs = Just 5})

    forM_ [("BUCKTRACKER_PORT", "bad"), ("BUCKTRACKER_DB_PATH", "  "), ("BUCKTRACKER_SQL_TRACE_MS", "0")] $ \(name, raw) ->
      it ("rejects an invalid " <> name <> ", naming it") $
        rejectedVariable (parseEnvConfig [(name, raw)]) `shouldBe` Just name

  describe "Cli.resolveConfig (AUDIT-42)" $ do
    let resolve cmd = resolveConfig cmd "default.db"
    it "falls back to port 8080 and the default path with an empty environment, --mcp included" $
      forM_ [Serve, McpServer McpReadOnly] $ \action ->
        resolve (Cmd action Nothing Nothing) [] `shouldBe` Right (Config 8080 "default.db" Nothing)

    it "rejects a bad BUCKTRACKER_PORT when serving" $
      rejectedVariable (resolve (Cmd Serve Nothing Nothing) [("BUCKTRACKER_PORT", "bad")]) `shouldBe` Just "BUCKTRACKER_PORT"

    forM_ [McpServer McpReadOnly, Backup DefaultBackupDest, IntegrityCheck, ExportArchive "out.json", InitDb] $ \action ->
      it ("ignores a bad BUCKTRACKER_PORT for " <> show action <> ", which never binds one") $
        fmap (.configDbPath) (resolve (Cmd action Nothing Nothing) [("BUCKTRACKER_PORT", "bad"), ("BUCKTRACKER_DB_PATH", "env.db")])
          `shouldBe` Right "env.db"

    it "still rejects a bad BUCKTRACKER_DB_PATH for --mcp" $
      rejectedVariable (resolve (Cmd (McpServer McpReadOnly) Nothing Nothing) [("BUCKTRACKER_DB_PATH", " ")])
        `shouldBe` Just "BUCKTRACKER_DB_PATH"

    it "lets --port/--db-path win over the environment, even over an invalid value there" $
      resolve (Cmd Serve (Just 9090) (Just "cli.db")) [("BUCKTRACKER_PORT", "bad"), ("BUCKTRACKER_DB_PATH", " ")]
        `shouldBe` Right (Config 9090 "cli.db" Nothing)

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

rejectedVariable :: Either ConfigError a -> Maybe String
rejectedVariable = either (Just . (.variable)) (const Nothing)
