module CliSpec (spec) where

import Cli (BackupDest (..), Cmd (..), CmdAction (..), cliParserInfo)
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

  it "MOD2-02: rejects an empty --db-path" $
    isParseFailure ["--db-path", ""] `shouldBe` True

  it "MOD2-04: parses the explicit 'serve' command as Serve" $
    parse ["serve"] `shouldBe` Just (Cmd Serve Nothing Nothing)

  it "MOD2-04: parses 'serve' alongside --port/--db-path overrides" $
    parse ["serve", "--port", "9090", "--db-path", "/tmp/x.db"]
      `shouldBe` Just (Cmd Serve (Just 9090) (Just "/tmp/x.db"))

parse :: [String] -> Maybe Cmd
parse args = getParseResult (execParserPure defaultPrefs cliParserInfo args)

isParseFailure :: [String] -> Bool
isParseFailure args = case execParserPure defaultPrefs cliParserInfo args of
  Failure _ -> True
  _ -> False
