-- Phase 2, migration 3 (Track C, Step 10): an optional IBAN per account.
--
-- Unlocks two Track C UX features: (1) auto-matching an uploaded
-- statement's own account IBAN to the right Bucktracker account before
-- import, and (2) auto-detecting an internal transfer when an imported
-- row's counterparty IBAN matches another Bucktracker account's iban.
-- Stored normalized (uppercase, no whitespace) by Domain.Account; NULL
-- means "not linked yet", same NULL-means-absent convention as
-- archived_at.

ALTER TABLE accounts ADD COLUMN iban TEXT;
