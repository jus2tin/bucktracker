# Track G Step G-2 Adversarial Security & Correctness Audit

- **Date:** 2026-12-08
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `a775eb3` (`feat(import): Track G Step G-2 — payee auto-categorization rules`) on branch `feat/track-g-step2-payee-rules`
- **Resolution Commit:** `4386741` (`fix(import): TG2-01/TG2-02 — save-rule ordering, single checkout, upsert tie-break`)
- **Specification:** [`docs/phases/track-g-daily-driver-polish-spec.md`](../phases/track-g-daily-driver-polish-spec.md) (§3, §6.1.2)
- **Verdict:** **PASS — RESOLVED IN `4386741`** (cleared for merge to `main`; `TG2-01` and `TG2-02` verified with Red-Green proof, mutation spot-check, `940` passing tests under `-Werror`, `0` HLint hints, and `stack bench --no-run-benchmarks` green).

---

## 1. Verified Strengths & Tautological/Lawfulness Audit

1. **Sealed Pure Matching Engine (`src/Domain/Import/Rules.hs`, `migrations/0008_payee_rules.sql`):**
   - `PayeeRule` is sealed behind `mkPayeeRule` / `unsafeReconstructPayeeRule` with unexported fields and read-only `HasField` instances (`DuplicateRecordFields, NoFieldSelectors`).
   - `PayeeRuleAction` (`ActionCategory CategoryId | ActionInflow | ActionTransfer AccountId`) mirrors `0008_payee_rules.sql`'s `CHECK` constraints in Haskell via `mkPayeeRuleAction`.
   - `findMatchingRule` deterministically skips archived rules and inactive targets (`IdSet CategoryId` / `IdSet AccountId`) and orders candidates by `(priority ASC, negate (matchSpecificity r.matchMode), r.id)`.
2. **Repository Safety & Preview/IBAN Ordering (`src/Db/PayeeRule.hs`, `src/Api/View/Import.hs`):**
   - `insertPayeeRule` and `unarchivePayeeRule` run inside `withImmediateTransactionE` with `requireActiveTarget` (`ArchivedTargetCategory` / `ArchivedTargetAccount`), preventing TOCTOU archive races (`AUDIT-34`).
   - `Api.View.Import.rowSelection` prioritizes `SelTransfer <$> matchingAccount row` (`AUDIT-14` IBAN match) ahead of `ruleSelection`, and keeps `AUDIT-13`'s single `<option selected>` invariant intact.
3. **QuickCheck Lawfulness & Non-Tautological Tests (`test/Domain/PayeeRuleSpec.hs`, `test/Db/PayeeRuleSpec.hs`, `test/Api/ImportSpec.hs`, `IdSpec`, `FormSpec`, `FieldSpec`):**
   - All hand-written `IdKey`, `FromHttpApiData`/`ToHttpApiData`, and `TextEnum`/`FromField`/`ToField` instances (`PayeeRuleId`, `PayeeMatchMode`), `findMatchingRule` determinism/permutation invariance, `0008` `CHECK` constraints, `/import/preview` + `saveRule` commit, IBAN precedence, and CSRF `403` on `/import/rules/:id/*` are non-tautologically tested (`938` examples, `0` HLint hints, `stack bench --no-run-benchmarks` green).

---

## 2. Adversarial Audit Findings (`TG2-01`..`TG2-02`)

### `TG2-01` [HIGH] `commitOneRow` Runs `upsertPayeeRuleForPayeeTx` Before Target Validation & Duplicate-Hash Check (`SQLError` `500` & Archived-Target Rule Creation)

- **Locations:**
  - `src/Db/Import.hs:252-259` (`commitOneRow`) and `:271-325` (`commitOneRowAction`)
- **Failure Mechanic:**
  1. `commitOneRow` invokes `PayeeRule.upsertPayeeRuleForPayeeTx` **before** `commitOneRowAction` inspects `hashes` or validates `criAction row`.
  2. **Unhandled `FOREIGN KEY constraint failed` (`SQLError` `500`):** If `criSaveRule row == True` and `criAction row` names a **nonexistent** `CategoryId` (or nonexistent `AccountId` on `CommitTransfer`), `INSERT INTO payee_rules` immediately hits SQLite's `REFERENCES categories(id)` / `REFERENCES accounts(id)` FK constraint and throws a raw `SQLError` (`500`) *before* `commitOneRowAction` reaches `unless (memberIdSet cid activeCategoryIds) (throwError ArchivedCategory)` or `insertTransferWithHashesInTx`'s `UnknownAccountId` check!
  3. **Duplicate-hash archived-target bypass:** If a row's `ImportHash` is already in `hashes` (`Set.member (criHash row) hashes` is `True`) and the row carries `criSaveRule = True` pointing to an **archived** category, `commitOneRowAction` hits the duplicate early-return (`pure (imported, hashes)`) without calling `throwError ArchivedCategory`. Because `upsertPayeeRuleForPayeeTx` already ran beforehand, SQLite silently inserts/updates an active `payee_rules` row pointing to an archived category.
- **Acceptance Criteria:**
  - [x] Move `when (criSaveRule row) (liftIO (PayeeRule.upsertPayeeRuleForPayeeTx ...))` out of `commitOneRow` into `commitOneRowAction`'s **non-duplicate** `otherwise` branch **after** the `case criAction row of ...` target validations and row insert succeed (still inside the same `withWriteTxE`), so both duplicate rows and invalid/nonexistent/archived targets never reach `upsertPayeeRuleForPayeeTx` (and FK checks yield clean `Left DomainError`s rather than `SQLError` `500`).
  - [x] Add Red-Green regression tests in `test/Db/ImportSpec.hs` covering: (a) `criSaveRule = True` with a nonexistent `CategoryId` returns `Left ArchivedCategory` (not `SQLError`); and (b) `criSaveRule = True` on an already-imported `ImportHash` with an archived `CategoryId` skips cleanly without creating a `payee_rules` row pointing to the archived category.
- **Status:** Resolved (`4386741`).

---

### `TG2-02` [MEDIUM] Double Pool Checkout & Uncoordinated Multi-Read in `/import` & Rule Handlers + Non-Deterministic Upsert Ordering

- **Locations:**
  - `src/Api/Import.hs:205-233` (`renderImportPage`, `archivePayeeRuleHandler`, `unarchivePayeeRuleHandler`, `deletePayeeRuleHandler`)
  - `src/Db/PayeeRule.hs:211-216` (`upsertPayeeRuleForPayeeTx`)
- **Failure Mechanic:**
  1. `archivePayeeRuleHandler`, `unarchivePayeeRuleHandler`, and `deletePayeeRuleHandler` each call `withConn` to mutate the rule, release the connection back to the pool, and then call `renderImportPage` which calls `withConn` a **second time** — violating Track B §1.4's single-pool-checkout-per-request invariant (`ARCHITECTURE.md`).
  2. Inside `renderImportPage`, three sequential non-transactional queries (`Db.loadAccountsSnapshot conn`, `Db.listCategories conn`, `PayeeRule.listPayeeRules conn`) run outside `withReadTx` instead of a single consistent snapshot.
  3. `Db.PayeeRule.upsertPayeeRuleForPayeeTx` (`src/Db/PayeeRule.hs:214`) selects `SELECT id FROM payee_rules WHERE match_mode = 'exact' AND pattern = ? COLLATE NOCASE` without `ORDER BY id`, making tie selection implementation-defined if legacy/manual rows ever share a case-folded pattern.
- **Acceptance Criteria:**
  - [x] Add `Db.Import.loadImportPageSnapshot :: DbConn -> IO ([Account], [Transaction], [Category], [PayeeRule])` wrapped in one `withReadTx` block, share a `renderImportPageConn :: DbConn -> Maybe Text -> AppM (Html ())` helper, and run `GET /import` plus `/import/rules/:id/{archive,unarchive,delete}` through **one** `withConn` pool checkout per request.
  - [x] Add `ORDER BY id` to `Db.PayeeRule.upsertPayeeRuleForPayeeTx`'s `SELECT id` query (`src/Db/PayeeRule.hs:214`).
  - [x] Run a temporary mutation spot-check on `TG2-01`, verify `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, and `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"` all pass cleanly.
- **Status:** Resolved (`4386741`).
