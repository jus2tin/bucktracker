# Adversarial Review — Track 7 Step `T7-2` (Web Portability Bundle, Restore & GDPR Erasure UI)

- **Date:** 2026-12-09
- **Reviewer:** Carbon / Gemini (Architect)
- **Reviewed Commit:** `5479d2b` on branch `feat/track-7-step2-web-portability-and-gdpr-ui`
- **Spec Baseline:** [`../phases/gdpr-portable-bundle-spec.md`](../phases/gdpr-portable-bundle-spec.md) (§§3.1, 4)
- **Verdict:** **PASS** — `T72-01` & `T72-02` verified resolved in `ba53c94` (`1,228` tests, `0` HLint hints; original `5479d2b` was `CHANGES REQUESTED`)

---

## Executive Summary

[`src/Api/Export.hs`](../../src/Api/Export.hs), [`src/Api/Settings.hs`](../../src/Api/Settings.hs), [`src/Domain/Export.hs`](../../src/Domain/Export.hs), [`src/Db/Archive.hs`](../../src/Db/Archive.hs), [`src/Db/Backup.hs`](../../src/Db/Backup.hs), and [`src/Db/Maintenance.hs`](../../src/Db/Maintenance.hs) cleanly wire all six Track 7 Step `T7-2` web endpoints (`1,228` passing tests, `0` HLint hints, strict `.hlint.yaml` `Db.Handle` boundary preserved, CSRF `403` + `10 MiB` `413` cap + real `400` confirmation-phrase rejections verified).

However, inspecting the snapshot download I/O lifecycle and the new integration tests surfaced **one high-severity Windows temp-file data leak (`T72-01`)** and **two weak/tautological test assertions (`T72-02`)** that should be fixed before merging `T7-2`.

---

## Findings Queue

### `T72-01` [HIGH] — Lazy `LBS.readFile` Inside `withSystemTempDirectory` Leaks Unencrypted `.db` Snapshots in `%TEMP%` on Windows

**Location:** [`src/Api/Export.hs#L253-L256`](../../src/Api/Export.hs#L253-L256)

**Failure Mechanics:**
```haskell
liftIO $ withSystemTempDirectory "bucktracker-export-snapshot" $ \dir -> do
  let destPath = dir </> "snapshot.db"
  backupResult <- Backup.backupToConn conn Backup.onlineStepPages Backup.onlineYieldMicros sourceDbPath destPath
  either (pure . Left) (const (Right <$> LBS.readFile destPath)) backupResult
```
`LBS.readFile destPath` uses lazy I/O: it opens `snapshot.db` and returns an unevaluated `LBS.ByteString` thunk whose OS file handle remains open when `withSystemTempDirectory` exits and runs `ignoringIOErrors (removeDirectoryRecursive dir)`.
- On **Windows**, deleting a directory containing an open file handle fails; `withSystemTempDirectory` swallows the `IOException` via `ignoringIOErrors`, **permanently leaving an unencrypted copy of the user's SQLite financial database inside `%TEMP%\bucktracker-export-snapshot-*`** on every `GET /export/snapshot.db` request.
- If a client disconnects before EOF or the thunk is never forced to completion, the file descriptor also stays open until GC.

**Fix & Acceptance Criteria:**
- [x] Replace `LBS.readFile destPath` with strict **`LBS.fromStrict <$> BS.readFile destPath`** (`Data.ByteString.readFile`), ensuring the file is read completely into memory and the OS file handle is closed **before** `withSystemTempDirectory` deletes `dir`. *(Resolved in `ba53c94`)*

---

### `T72-02` [MEDIUM] — Tautological Restore Round-Trip & Header-Only Snapshot Tests (`GEMINI.md` §6 Review Gate)

**Locations:**
- [`test/Api/ExportSpec.hs#L274-L284`](../../test/Api/ExportSpec.hs#L274-L284) (`GET /export/snapshot.db`)
- [`test/Api/ExportSpec.hs#L316-L323`](../../test/Api/ExportSpec.hs#L316-L323) (`POST /export/restore-json`)

**Gaps Identified:**
1. **Header-only snapshot check (`#L274-L284`):** The test title claims `"a verified SQLite file, queryable after a real write"`, but only checks `"SQLite format 3\NUL" \`LBS.isPrefixOf\` simpleBody response`. A truncated 16-byte response would pass.
2. **Tautological restore round-trip (`#L316-L323`):** The test creates `"Checking"`, downloads `archive.json`, and immediately posts it back to the **same unmodified DB** before asserting `"Checking"` is still present. A no-op handler returning `200` without touching SQLite would pass.

**Fix & Acceptance Criteria:**
- [x] In `GET /export/snapshot.db`, write `simpleBody response` into a `withSystemTempDirectory` file, open it with SQLite, and assert `SELECT name FROM accounts` returns `[Only ("Checking" :: Text)]`. *(Resolved in `ba53c94`)*
- [x] In `POST /export/restore-json`, mutate the live DB **after** `GET /export/archive.json` (create `"After Export"`) and **before** `POST /export/restore-json`, then assert `"Checking"` is present **and** `"After Export"` is gone. *(Resolved in `ba53c94`)*

---

## Architectural Notes (Approved — No Changes Needed)
- Adding `temporary` to `library` dependencies (already in `tests`, zero new transitive packages) and `HasDbPath` / `appDbPath` / `connDbPath` on `AppEnv` / `ConnEnv` cleanly preserves the `.hlint.yaml` `Db.Handle` boundary. (`AUDIT-39` will fold `HasDbPath` alongside the other `Has*` classes into `HasAppEnv`.)
