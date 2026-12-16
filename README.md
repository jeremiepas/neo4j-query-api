# neo4j-query-api

[![CI](https://github.com/jeremiepas/neo4j-query-api/actions/workflows/ci.yml/badge.svg)](https://github.com/jeremiepas/neo4j-query-api/actions/workflows/ci.yml)
[![Hackage](https://img.shields.io/hackage/v/neo4j-query-api.svg)](https://hackage.haskell.org/package/neo4j-query-api)
[![hackage.avionix](https://img.shields.io/endpoint?url=https%3A%2F%2Fgithub.com%2Fjeremiepas%2Fneo4j-query-api%2Freleases%2Flatest%2Fdownload%2Fhackage-avionix.json)](https://hackage.avionix.space/package/neo4j-query-api)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

A client for the HTTP Query API (v2) of Neo4j 5.

## Use it

Add the package to the `build-depends` of your cabal file:

```cabal
build-depends: neo4j-query-api ^>=0.1
```

## Example

```haskell
import Database.Neo4j.QueryApi

settings = Neo4jSettings
  { neo4jBaseUrl = "http://localhost:7475"
  , neo4jUserName = "neo4j"
  , neo4jSecret = "password"
  , neo4jMarker = "meta|agent-memory"
  }
conn <- newConnection settings
result <- runExceptT $ query conn Nothing "RETURN 1 AS ok" []
```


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
