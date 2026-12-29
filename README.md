# neo4j-query-api

[![CI](https://github.com/jeremiepas/neo4j-query-api/actions/workflows/ci.yml/badge.svg)](https://github.com/jeremiepas/neo4j-query-api/actions/workflows/ci.yml)
[![Hackage](https://img.shields.io/hackage/v/neo4j-query-api.svg)](https://hackage.haskell.org/package/neo4j-query-api)
[![hackage.avionix](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fjeremiepas%2Fneo4j-query-api%2Fbadges%2Fhackage-avionix.json)](https://hackage.avionix.space/package/neo4j-query-api)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

A client for the HTTP Query API (v2) of Neo4j 5.

## Use it

Add the package to the `build-depends` of your cabal file:

```cabal
build-depends: neo4j-query-api ^>=0.1
```

## Example

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Database.Neo4j.QueryApi

main :: IO ()
main = do
  conn <- newConn Neo4jSettings
    { neo4jBaseUrl = "http://localhost:7474"
    , neo4jDatabase = "neo4j"
    , neo4jUserName = "neo4j"
    , neo4jSecret = "password"
    }
  rows <- query conn "RETURN $n AS n" [("n", ParamInt 1)]
  print rows -- Right [[CInt 1]]
```

`query` runs one statement in a transaction of its own and returns its rows, or a `Neo4jError`.

### Read only

`queryIn ReadAccess` sends the statement in the read access mode of the API. The server itself
refuses a statement that writes, and a cluster may route the statement to a reader:

```haskell
people <- queryIn ReadAccess conn "MATCH (p:Person) RETURN p.name" []
```

### Several statements, committed together

`withTransaction` opens an explicit transaction and gives it to an action. The transaction is
committed when the action returns a `Right`. It is rolled back when the action returns a `Left` or
throws, and nothing the action wrote is kept:

```haskell
result <- withTransaction conn $ \tx -> do
  debit <- queryTx tx "MATCH (a:Account {id: $id}) SET a.balance = a.balance - 10" [("id", ParamInt 1)]
  credit <- queryTx tx "MATCH (a:Account {id: $id}) SET a.balance = a.balance + 10" [("id", ParamInt 2)]
  pure (debit >> credit)
```

`withTransactionIn ReadAccess` does the same in the read access mode. The server rolls back a
transaction left idle longer than its `server.queryapi.transaction_idle_timeout`, and a statement
that fails closes its transaction. Explicit transactions need a single instance or Aura.

## Build and test

The compiler and cabal are pinned with [devenv](https://devenv.sh):

```bash
devenv shell -- lib-ci      # build, tests, cabal check, docs, and a build from the source tarball
devenv shell -- lib-test    # the tests only
```

Without devenv, a GHC listed in `tested-with` and `cabal test` are enough.

## Versions and releases

Versions follow the [Package Versioning Policy](https://pvp.haskell.org). Each release is a tag
`v<version>`, a GitHub release with the source tarball, and the same tarball on
[Hackage](https://hackage.haskell.org/package/neo4j-query-api). See [CHANGELOG.md](CHANGELOG.md).

## Contributing

Issues and pull requests are welcome: see [CONTRIBUTING.md](CONTRIBUTING.md). To report a
vulnerability, see [SECURITY.md](SECURITY.md).

## License

[MIT](LICENSE)
