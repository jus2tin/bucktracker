CREATE TABLE api_tokens (
    id           INTEGER PRIMARY KEY,
    name         TEXT    NOT NULL CHECK (length(trim(name, char(9, 10, 13, 32))) > 0 AND length(name) <= 80),
    token_sha256 TEXT    NOT NULL UNIQUE CHECK (length(token_sha256) = 64),
    scopes       TEXT    NOT NULL CHECK (length(trim(scopes, char(9, 10, 13, 32))) > 0),
    created_at   TEXT    NOT NULL,
    last_used_at TEXT,
    revoked_at   TEXT
) STRICT;

CREATE TABLE webhooks (
    id          INTEGER PRIMARY KEY,
    name        TEXT    NOT NULL CHECK (length(trim(name, char(9, 10, 13, 32))) > 0 AND length(name) <= 80),
    target_url  TEXT    NOT NULL CHECK (length(trim(target_url, char(9, 10, 13, 32))) > 0 AND length(target_url) <= 500),
    secret_hex  TEXT    NOT NULL CHECK (length(secret_hex) = 64),
    event_types TEXT    NOT NULL CHECK (length(trim(event_types, char(9, 10, 13, 32))) > 0),
    is_enabled  INTEGER NOT NULL DEFAULT 1 CHECK (is_enabled IN (0, 1)),
    created_at  TEXT    NOT NULL
) STRICT;
