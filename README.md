# Bucktracker

A personal zero-based / envelope budget and money tracker (a YNAB
alternative), built in Haskell with Servant, Lucid and HTMX. Runs
locally, no account, no cloud, no auth. Every amount is stored and
computed in whole integer cents — never floating point — and the
SQLite database runs in WAL mode for safe concurrent reads during
writes.

## Quickstart

Requires [Stack](https://docs.haskellstack.org/) (resolver
`lts-24.68`, GHC 9.10.3 — Stack installs the right GHC for you).

```sh
stack build --fast                                    # compile (library + executable)
stack test                                            # hspec + QuickCheck: Domain, Db, Api
stack run                                             # start the server (http://localhost:8080)
stack exec bucktracker-exe -- --init-db               # create an empty database (if missing) and apply migrations
stack exec bucktracker-exe -- --backup                # create a verified, timestamped backup (in a backups/ folder beside the database)
stack exec bucktracker-exe -- --integrity-check       # run SQLite PRAGMA integrity_check
```

The database and its migrations are set up automatically on first server
start (`stack run`) — or explicitly with `--init-db`. Both `--backup` and
`--integrity-check` require an existing database file and will never
create, migrate, or alter WAL mode on a missing or stale file.

## Configuration

Both environment variables are optional; sensible defaults apply if
you set neither.

| Variable | Default | Meaning |
|---|---|---|
| `BUCKTRACKER_PORT` | `8080` | HTTP port the Warp server listens on (loopback-only, `127.0.0.1` — see `DECISIONS.md` §8, H-1/H-2) |
| `BUCKTRACKER_DB_PATH` | `%APPDATA%\bucktracker\bucktracker.db` on Windows (the XDG data directory otherwise) | Path to the SQLite database file |

## Where to go next

- **[`ARCHITECTURE.md`](ARCHITECTURE.md)** — the "Owner's Manual": how
  a browser click becomes a database write and back, how the
  budgeting math (Ready to Assign, month rollover, splits, transfers,
  reconciliation) actually works, and a quick-reference table for
  "where do I change X?".
- **[`DECISIONS.md`](DECISIONS.md)** — the full reasoning behind every
  technical choice, known v0.1 limitations, and what's deliberately
  still open or deferred.
- **[`CLAUDE.md`](CLAUDE.md)** — the coding standards and conventions
  this codebase holds itself to (total functions only, type-safe IDs
  and money, where each kind of code belongs).
- **[`docs/`](docs/README.md)** — project governance and paper trail
  (Product Owner / Architect / Developer workflow, adversarial milestone
  reviews in `docs/reviews/`, step-by-step phase plans in `docs/phases/`,
  and developer handoff logs in `docs/handoffs/`).
