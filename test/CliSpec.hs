module CliSpec (spec) where

import Cli (BackupDest (..), Cmd (..), CmdAction (..), ImportMode (..), McpWriteMode (..), cliParserInfo)
import Options.Applicative (ParserResult (Failure), defaultPrefs, execParserPure, getParseResult)
import Test.Hspec

spec :: Spec
spec = describe "Cli.cliParserInfo" $ do
  it "defaults to Serve, with no --port/--db-path override, given no arguments" $
    parse [] `shouldBe` Just (Cmd Serve Nothing Nothing)

  it "parses --init-db" $
    parse ["--init-db"] `shouldBe` Just (Cmd InitDb Nothing Nothing)

  it "parses --integrity-check" $
    parse ["--integrity-check"] `shouldBe` Just (Cmd IntegrityCheck Nothing Nothing)

  it "parses a bare --backup as the default destination" $
    parse ["--backup"] `shouldBe` Just (Cmd (Backup DefaultBackupDest) Nothing Nothing)

  it "parses --backup DEST as an explicit destination" $
    parse ["--backup", "/tmp/out.db"] `shouldBe` Just (Cmd (Backup (BackupDestAt "/tmp/out.db")) Nothing Nothing)

  it "parses --port and --db-path as overrides alongside the default Serve action" $
    parse ["--port", "9090", "--db-path", "/tmp/x.db"]
      `shouldBe` Just (Cmd Serve (Just 9090) (Just "/tmp/x.db"))

  it "parses --port/--db-path alongside a one-shot action too" $
    parse ["--integrity-check", "--port", "9090"] `shouldBe` Just (Cmd IntegrityCheck (Just 9090) Nothing)

  it "rejects an unrecognized flag" $
    isParseFailure ["--bogus"] `shouldBe` True

  it "rejects a non-numeric --port" $
    isParseFailure ["--port", "notanumber"] `shouldBe` True

  it "MOD2-02: rejects --port 0 (below the valid 1-65535 range)" $
    isParseFailure ["--port", "0"] `shouldBe` True

  it "MOD2-02: rejects --port 99999 (above the valid 1-65535 range)" $
    isParseFailure ["--port", "99999"] `shouldBe` True

  it "AUDIT-36: rejects --port 0x1F90 (a hex literal Text.Read.readEither would have accepted as 8080)" $
    isParseFailure ["--port", "0x1F90"] `shouldBe` True

  it "AUDIT-36: rejects --port (8080) (a parenthesized literal Text.Read.readEither would have accepted)" $
    isParseFailure ["--port", "(8080)"] `shouldBe` True

  it "AUDIT-36: rejects --port 18446744073709559696 (2^64 + 8080, which readEither silently wraps to 8080)" $
    isParseFailure ["--port", "18446744073709559696"] `shouldBe` True

  it "MOD2-02: rejects an empty --db-path" $
    isParseFailure ["--db-path", ""] `shouldBe` True

  it "MOD2-04: parses the explicit 'serve' command as Serve" $
    parse ["serve"] `shouldBe` Just (Cmd Serve Nothing Nothing)

  it "MOD2-04: parses 'serve' alongside --port/--db-path overrides" $
    parse ["serve", "--port", "9090", "--db-path", "/tmp/x.db"]
      `shouldBe` Just (Cmd Serve (Just 9090) (Just "/tmp/x.db"))

  it "Track 7 Step T7-1: parses --export-archive PATH" $
    parse ["--export-archive", "/tmp/archive.json"]
      `shouldBe` Just (Cmd (ExportArchive "/tmp/archive.json") Nothing Nothing)

  it "Track 7 Step T7-1: parses --import-archive PATH --into-empty" $
    parse ["--import-archive", "/tmp/archive.json", "--into-empty"]
      `shouldBe` Just (Cmd (ImportArchive "/tmp/archive.json" IntoEmpty) Nothing Nothing)

  it "Track 7 Step T7-1: parses --import-archive PATH --replace-with-backup" $
    parse ["--import-archive", "/tmp/archive.json", "--replace-with-backup"]
      `shouldBe` Just (Cmd (ImportArchive "/tmp/archive.json" ReplaceWithBackup) Nothing Nothing)

  it "Track 7 Step T7-1: rejects --import-archive without either --into-empty or --replace-with-backup" $
    isParseFailure ["--import-archive", "/tmp/archive.json"] `shouldBe` True

  it "Track 7 Step T7-1: parses --erase-ledger --confirm-erase together" $
    parse ["--erase-ledger", "--confirm-erase"] `shouldBe` Just (Cmd EraseLedger Nothing Nothing)

  it "Track 7 Step T7-1: rejects a bare --erase-ledger without --confirm-erase" $
    isParseFailure ["--erase-ledger"] `shouldBe` True

  it "Track 8: parses --reset-db --yes-i-am-sure together" $
    parse ["--reset-db", "--yes-i-am-sure"] `shouldBe` Just (Cmd ResetDb Nothing Nothing)

  it "Track 8: rejects a bare --reset-db without --yes-i-am-sure" $
    isParseFailure ["--reset-db"] `shouldBe` True

  it "Track 9 Step API-4: parses a bare --mcp as McpServer McpReadOnly" $
    parse ["--mcp"] `shouldBe` Just (Cmd (McpServer McpReadOnly) Nothing Nothing)

  it "Track 9 Step API-4: parses --mcp --allow-writes as McpServer McpAllowWrites" $
    parse ["--mcp", "--allow-writes"] `shouldBe` Just (Cmd (McpServer McpAllowWrites) Nothing Nothing)

  it "Track 9 Step API-4: rejects a bare --allow-writes without --mcp" $
    isParseFailure ["--allow-writes"] `shouldBe` True

parse :: [String] -> Maybe Cmd
parse args = getParseResult (execParserPure defaultPrefs cliParserInfo args)

isParseFailure :: [String] -> Bool
isParseFailure args = case execParserPure defaultPrefs cliParserInfo args of
  Failure _ -> True
  _ -> False
