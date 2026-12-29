# Changelog

All notable changes to `neo4j-query-api` are listed here. Versions follow the
[Package Versioning Policy](https://pvp.haskell.org): `A.B.C.D`, where `A.B` changes when the API
breaks, `C` when something is added and `D` for a fix.

## Unreleased

## 0.1.1.0 — 2026-12-29

- Added explicit transactions: `withTransaction` opens a transaction, gives it to an action that
  runs its statements with `queryTx` (or `rawRequestTx`), commits when the action returns a
  `Right`, and rolls back when it returns a `Left` or throws. `withTransactionIn` does the same in
  a given access mode.
- Added the access mode of the API: `queryIn ReadAccess` (and `rawRequestIn`, `statementBodyIn`)
  sends `"accessMode": "Read"`, so the server refuses a statement that writes and a cluster may
  route it to a reader. `query` is unchanged and names no access mode.
- The lower bound of `aeson` is now 2.2 (it was 2.3).

## 0.1.0.0 — 2026-12-04

- First version, extracted from two applications that each had their own copy of this code.
