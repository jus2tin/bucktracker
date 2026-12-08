# Track G Step G-4 Adversarial Security & Correctness Audit

- **Date:** 2026-12-08
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `625ea3e` (`feat(import,export): Track G Step G-4 — generic CSV/YNAB imports and formula-safe ledger export`) on branch `feat/track-g-step4-csv-and-export`
- **Resolution Commit:** `899422b` (`fix(import): TG4-01/TG4-02 — preserve signed CSV amounts, stop blocking YNAB/IBAN-less CSV imports`)
- **Specification:** [`docs/phases/track-g-daily-driver-polish-spec.md`](../phases/track-g-daily-driver-polish-spec.md) (§5, §6.1.4)
- **Verdict:** **PASS — RESOLVED IN `899422b`** (cleared for merge to `main`; `TG4-01` and `TG4-02` verified with Red-Green proof, mutation spot-check, `1,010` passing tests under `-Werror`, `0` HLint hints, and `stack bench --no-run-benchmarks` green).

---

## 1. Verified Strengths & Tautological/Lawfulness Audit

1. **Formula Injection Defense & Export Integrity (`src/Domain/Export.hs`, `src/Db/Export.hs`, `src/Api/Export.hs`):**
   - `sanitizeCsvCell` (`src/Domain/Export.hs:89-92`) guards all six formula/control trigger prefixes (`=`, `+`, `-`, `@`, `\t`, `\r`) with a leading `'` on every text field while keeping `amountEur` clean; `csvField` quotes RFC 4180 delimiters/quotes/CR/LF accurately.
   - `GET /export`, `GET /export/ledger.csv`, and `GET /export/ledger.json` (`exportVersion: 1`) each execute a single `Db.Export.loadExportSnapshot` (`withReadTx`) inside one `withConnEnv` checkout, and `ToJSON` DTO instances are all `Generic`-derived (`deriving stock (Generic)` + `deriving anyclass (ToJSON)`).
   - No new non-derived lawful type-class instances were introduced beyond `Accept`/`MimeRender` custom charset wrappers on `CsvUtf8`/`JsonUtf8`.
2. **YNAB Ragged-Row Handling & Golden Fixtures (`src/Domain/Import/Csv.hs`, `test/Domain/ImportSpec.hs`, `test/Api/ExportSpec.hs`):**
   - `rowFieldFromEnd` cleanly handles YNAB CSV rows that drop empty trailing/subcategory columns, all three `test/fixtures/eu-banks/` golden fixtures (`ing_nl_sample.csv`, `ynab_register_sample.csv`, `rabobank_sample.camt053.xml`) pass, `/export` passes `SecuritySpec` strict CSP, and the `sanitizeCsvCell` mutation spot-check (`=`/`@`) passed (`1004 examples, 0 failures`, `0` HLint hints).

---

## 2. Adversarial Audit Findings (`TG4-01`..`TG4-02`)

### `TG4-01` [HIGH] `parseGenericCsv` Strips Negative Signs on Single Signed-Amount CSVs

- **Locations:**
  - `src/Domain/Import/Csv.hs:342-352` (`genericRowFrom` -> `resolveAmount`)
- **Failure Mechanic:**
  1. Spec §5.1 requires Generic CSV imports to support *"signed or separate Credit/Debit columns"*.
  2. When a Generic CSV has a single signed `Amount` column (`gcDirection cols == Nothing`), `resolveAmount` (`src/Domain/Import/Csv.hs:345-351`) still maps `centsAbs` over `parseSignedEuros` and returns `Right mag` directly when `gcDirection cols == Nothing`.
  3. Any negative expense in a signed-amount CSV (e.g. `"-42.50"`) is silently turned into a positive inflow (`+42.50`). (`ing_nl_sample.csv` happened to use ING's `Bedrag (EUR)` + `Af Bij` direction column, masking this bug.)
- **Acceptance Criteria:**
  - [x] Preserve the parsed signed `Cents` from `parseSignedEuros (stripEuroSign magText)` when `gcDirection cols == Nothing`, applying `centsAbs` only when `Just di <- gcDirection cols` before `applyDirection`.
  - [x] Add Red-Green unit tests in `test/Domain/ImportSpec.hs` covering: (a) a single signed `Amount` column CSV (`"-42.50"` → `cents (-4250)`, `"+2500.00"` / `"2500.00"` → `cents 250000`); and (b) a separate `Credit`/`Debit` column-pair CSV.
- **Status:** Resolved (`899422b`).

---

### `TG4-02` [HIGH] `ibanConflict` Rejects Valid YNAB & IBAN-Less Generic CSV Uploads on IBAN-Linked Accounts

- **Locations:**
  - `src/Api/Import.hs:288-305` (`ibanConflict`)
- **Failure Mechanic:**
  1. For any Bucktracker account with an `iban` linked (the standard setup from Track C), `ibanConflict` unconditionally compares `normalize stmt.accountRef == normalize (ibanToText accountIban)` when `stmt.format` is `FormatYnab` or `FormatCsv`.
  2. YNAB CSV exports carry free-text account names (`stmt.accountRef = "Checking"`, never an IBAN), and IBAN-less Generic CSVs carry `stmt.accountRef = ""`. Both unconditionally trigger `"<Account> is linked to a different IBAN than this statement (...). Nothing was imported."`, making YNAB CSV import completely unusable on IBAN-linked accounts!
- **Acceptance Criteria:**
  - [x] Skip `ibanConflict` (`Nothing`) for `FormatYnab` (free-text YNAB account names are never IBANs), and for `FormatCsv` skip `ibanConflict` whenever `mkIban stmt.accountRef` is `Nothing` (only enforce mismatch blocking when the Generic CSV actually provides a valid IBAN in `stmt.accountRef`, such as `ing_nl_sample.csv`'s `"NL91INGB0001234567"`).
  - [x] Add Red-Green HTTP tests in `test/Api/ImportSpec.hs` proving: (a) uploading `ynab_register_sample.csv` onto an IBAN-linked account succeeds (`200`, preview rendered without IBAN conflict); (b) uploading an IBAN-less Generic CSV onto an IBAN-linked account succeeds (`200`); and (c) uploading `ing_nl_sample.csv` (which *does* carry `"NL91INGB0001234567"`) onto an account linked to a different IBAN still rejects with the conflict banner.
  - [x] Run a temporary mutation spot-check on `TG4-01` or `TG4-02`, verify `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, and `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"` all pass cleanly.
- **Status:** Resolved (`899422b`).
