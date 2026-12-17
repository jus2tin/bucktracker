ALTER TABLE category_groups ADD COLUMN is_savings_group INTEGER NOT NULL DEFAULT 0 CHECK (is_savings_group IN (0, 1));

UPDATE category_groups SET is_savings_group = 1 WHERE lower(name) = lower('Savings Goals');
