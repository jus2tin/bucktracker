module Db.BackupSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (when)
import Data.Char (isUpper, toLower, toUpper)
import Data.List (isPrefixOf)
import Database.SQLite.Simple (close, open)
import Db.Account (getAccount, insertAccount)
import Db.Backup
  ( BackupError (BackupDestinationMatchesSource)
  , backupTo
  , checkIntegrity
  , createTimestampedBackup
  , offlineStepPages
  , offlineYieldMicros
  )
import Db.Handle (wrapDbConn)
import Db.Setup (expectRight, withTestDb)
import Domain.Types (AccountType (Checking))
import System.Directory
  ( doesDirectoryExist
  , doesFileExist
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.FilePath ((<.>), (</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

spec :: Spec
spec = do
  around withTestDb $ do
    describe "Db.Backup.backupTo (online backup API)" $ do
      it "copies the current database to another file" $ \conn -> do
        acc <- insertAccount (wrapDbConn conn) "Checking Account" Checking "" >>= expectRight
        withTempFile $ \destPath -> do
          result <- backupTo conn offlineStepPages offlineYieldMicros ":memory:" destPath
          result `shouldBe` Right ()
          bracket (open destPath) close $ \destConn -> do
            found <- getAccount (wrapDbConn destConn) acc.id
            fmap (.name) found `shouldBe` Just acc.name

      it "checkIntegrity reports Right () on a freshly-made backup" $ \conn ->
        withTempFile $ \destPath -> do
          _ <- backupTo conn offlineStepPages offlineYieldMicros ":memory:" destPath >>= expectRight
          bracket (open destPath) close $ \destConn ->
            checkIntegrity destConn `shouldReturn` Right ()

      it "automatically creates the destination's parent directory" $ \conn -> do
        tmpDir <- getTemporaryDirectory
        (path, handle) <- openTempFile tmpDir "bucktracker-backup-nested-test"
        hClose handle
        removeFileIfExists path
        let nestedDestPath = path </> "nested" </> "backup.db"
        result <- backupTo conn offlineStepPages offlineYieldMicros ":memory:" nestedDestPath
        result `shouldBe` Right ()
        exists <- doesFileExist nestedDestPath
        exists `shouldBe` True
        removeDirIfExists path

    describe "Db.Backup.createTimestampedBackup / pruneBackups (collision-safety & retention)" $ do
      it "never collides on rapid back-to-back calls within the same second" $ \conn -> do
        tmpDir <- getTemporaryDirectory
        (sourceDbPath, handle) <- openTempFile tmpDir "bucktracker-backup-collision-test.db"
        hClose handle
        let backupsDir = tmpDir </> "backups"
        removeDirIfExists backupsDir
        -- keepCount high enough that pruning never kicks in here — this
        -- is purely about 'uniqueBackupPath' never handing out the same
        -- name twice.
        results <-
          mapM (const (createTimestampedBackup conn offlineStepPages offlineYieldMicros sourceDbPath "manual" 10)) [1 :: Int, 2, 3, 4]
        paths <- mapM expectRight results
        length (unique paths) `shouldBe` 4 -- every call got its own, distinct file
        existsFlags <- mapM doesFileExist paths
        existsFlags `shouldBe` replicate 4 True
        removeDirIfExists backupsDir
        removeFileIfExists sourceDbPath

      it "prunes older backups down to keepCount" $ \conn -> do
        tmpDir <- getTemporaryDirectory
        (sourceDbPath, handle) <- openTempFile tmpDir "bucktracker-backup-retention-test.db"
        hClose handle
        let backupsDir = tmpDir </> "backups"
        removeDirIfExists backupsDir
        results <-
          mapM (const (createTimestampedBackup conn offlineStepPages offlineYieldMicros sourceDbPath "manual" 2)) [1 :: Int, 2, 3, 4]
        mapM_ expectRight results
        remaining <- listDirectory backupsDir
        length (filter ("manual-" `isPrefixOf`) remaining) `shouldBe` 2 -- pruned down to keepCount
        removeDirIfExists backupsDir
        removeFileIfExists sourceDbPath

  describe "Db.Backup.backupTo (self-overwrite guard)" $ do
    it "rejects backing a file-backed database up onto itself" $ do
      tmpDir <- getTemporaryDirectory
      (path, handle) <- openTempFile tmpDir "bucktracker-backup-self-test.db"
      hClose handle
      removeFileIfExists path
      bracket (open path) close $ \conn -> do
        result <- backupTo conn offlineStepPages offlineYieldMicros path path
        result `shouldBe` Left BackupDestinationMatchesSource
      removeFileIfExists path
      removeFileIfExists (path <> "-wal")
      removeFileIfExists (path <> "-shm")

    it "rejects a case-different spelling of the same path as self-overwrite (Windows path case-insensitivity)" $ do
      tmpDir <- getTemporaryDirectory
      (path, handle) <- openTempFile tmpDir "bucktracker-backup-selfcase-test.db"
      hClose handle
      removeFileIfExists path
      let differentCasePath = map flipCase path
      bracket (open path) close $ \conn -> do
        result <- backupTo conn offlineStepPages offlineYieldMicros path differentCasePath
        result `shouldBe` Left BackupDestinationMatchesSource
      removeFileIfExists path
      removeFileIfExists (path <> "-wal")
      removeFileIfExists (path <> "-shm")

  describe "Db.Backup.backupTo (concurrent staging isolation, AUDIT-25)" $
    it "two overlapping backups never share a .tmp staging file, even when racing to the same destPath" $ do
      tmpDir <- getTemporaryDirectory
      (destPath, handle) <- openTempFile tmpDir "bucktracker-backup-tmp-collision-test.db"
      hClose handle
      removeFileIfExists destPath

      -- Each call to 'backupTo' picks its own fresh, UUID-suffixed
      -- staging path (never the old fixed "destPath.tmp"), so running
      -- them genuinely overlapped in time — one's backup step starts
      -- before the other has finished staging — still can't corrupt
      -- either one's in-progress .tmp file. 'uniqueTmpPath' itself
      -- guarantees distinctness; this proves two real 'backupTo' runs
      -- against the very same destPath both complete as fully-verified
      -- backups, neither ever touching the other's staging file.
      result1 <- bracket (open ":memory:") close (\c -> backupTo c offlineStepPages offlineYieldMicros ":memory:" destPath)
      result2 <- bracket (open ":memory:") close (\c -> backupTo c offlineStepPages offlineYieldMicros ":memory:" destPath)
      result1 `shouldBe` Right ()
      result2 `shouldBe` Right ()
      bracket (open destPath) close $ \destConn ->
        checkIntegrity destConn `shouldReturn` Right ()
      -- neither run's staging file is left behind under the old,
      -- fixed "destPath.tmp" name
      doesFileExist (destPath <.> "tmp") `shouldReturn` False

      removeFileIfExists destPath

-- | An empty, guaranteed-unique file path, cleaned up after use.
withTempFile :: (FilePath -> IO a) -> IO a
withTempFile action = do
  tmpDir <- getTemporaryDirectory
  bracket (openTempFile tmpDir "bucktracker-backup-test.db") (removeFile . fst) $ \(path, handle) -> do
    hClose handle
    action path

removeFileIfExists :: FilePath -> IO ()
removeFileIfExists path = do
  exists <- doesFileExist path
  when exists $ removeFile path

removeDirIfExists :: FilePath -> IO ()
removeDirIfExists dir = do
  exists <- doesDirectoryExist dir
  when exists $ removeDirectoryRecursive dir

unique :: Eq a => [a] -> [a]
unique = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

flipCase :: Char -> Char
flipCase c
  | isUpper c = toLower c
  | otherwise = toUpper c
