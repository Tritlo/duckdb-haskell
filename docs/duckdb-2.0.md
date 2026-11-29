# DuckDB 2.0

`duckdb-ffi` 2.1.0.0 and `duckdb-simple` 1.1.0.0 target DuckDB 2.1.0 at the
pinned commit. `duckdb-simple` uses the V2 API and requires exactly DuckDB
2.1.0. The package version selects the supported native API. See
[MIGRATION.md](../MIGRATION.md) for upgrade instructions.

## Pinned API

The client headers in `duckdb-ffi/cbits/duckdb.h` and `duckdb_v2.h` come from
upstream `main` at commit
[c3bea7d613bd28a9ef7408b12d55e2134ba2e83a](https://github.com/duckdb/duckdb/commit/c3bea7d613bd28a9ef7408b12d55e2134ba2e83a),
the base of the 2.1.0 release. `duckdb-ffi/vendor/duckdb-api.json` records
this commit with the ref `v2.1.0`.
`duckdb-ffi/cbits/duckdb-LICENSE` contains the upstream license.
The headers and license are unmodified upstream files.
`duckdb-ffi/vendor/upstream.sha256` records their SHA256 digests.
`duckdb-ffi/vendor/duckdb-api.json` records the source commit and the native
source archive that Nix builds.

Builds use the checked-in headers directly. Cabal installs both client headers,
`duckdb_arrow.h`, the two extension headers, and `duckdb-LICENSE` with the
library. Package users do not need LLVM or hs-bindgen. The pin update and download scripts are maintainer
tools outside the Hackage packages.

The retained header declares 548 functions. It includes nanosecond TIMESTAMPTZ
values and the `DUCKDB_ERROR_DATA_CORRUPTION` and
`DUCKDB_ERROR_RESOURCE_IN_USE` error tags, and DuckDB 2.1 adds
`DUCKDB_TYPE_GEOGRAPHY`. The V2 header declares 748 functions. Its upstream
function-table version is still 2.0.0. The extension footer must name the binary
release, `v2.1.0`. See [extension packaging](../dev/extensions/PACKAGING.md).

## Generated modules

Both client APIs are generated with `hs-bindgen` 1.0. `Database.DuckDB.FFI`
exposes the retained API.
`Database.DuckDB.FFI.V2` exposes the V2 API. `duckdb-simple` uses V2 handles for its connection, statement,
result, conversion, callback, and Arrow backends. See
[the V2 backend notes](../dev/v2-migration.md) for its contracts and native
limits.

Each generated module has its own native types. Equal C layouts do not make
the corresponding Haskell types interchangeable. Keep handles and enums from
the two APIs separate. Their result, connection, error, and ownership
contracts differ. File flag 4 means exclusive creation in the retained API and
truncation in V2.

The generator supplies layouts, typed callbacks, const pointers, and adapters
for structures passed by value. The V2 bindings include unstable functions and
require the matching native release. The generated C source enables
`DUCKDB_V2_API_ALLOW_UNSTABLE` explicitly. Ownership, callback lifetimes,
exception handling, Arrow release operations, and value conversion remain in
the calling code.

Generate the artefacts before building a checkout:

```sh
nix-shell dev/nix/generate.nix --run 'dev/bindings/generate-bindings.sh --check'
```

Generation verifies identical Haskell output for x86_64 and aarch64 Linux,
x86_64 and arm64 macOS, and the native target. It fails if a native function
has no binding. The generated C files contain ABI assertions. Compilation
checks their sizes, alignments, and field offsets against the pinned headers.
These checks do not replace runtime ownership tests.

The generated Haskell modules and ABI-check C files are build artefacts in
`duckdb-ffi/generated/`. Git ignores that directory. CI generates and checks
the artefacts, then passes them to the build jobs. `generated.sha256` records
the expected output. Source archives include the generated files. Package
users do not need the generator or Clang. Local Docker and Nix builds require
these artefacts too.

## Ownership

Raw V2 callers must follow the ownership rules in the header documentation.
Do not destroy borrowed handles. Keep callback function pointers alive until
DuckDB releases the registration. Catch Haskell exceptions inside callbacks
and report failures through the native error handle.

After a `duckdb_v2_result_render_box` error, check the result slot and destroy
any owned handle that remains. The pinned implementation checks the render mode
and view arguments before it transfers ownership. These argument errors leave
the result intact. After transfer, it clears the slot on success and failure.
See the [validation before transfer](https://github.com/duckdb/duckdb/blob/c3bea7d613bd28a9ef7408b12d55e2134ba2e83a/src/main/capi/v2/capi_v2_result.cpp#L469).

The [upstream versioning rules](https://github.com/duckdb/duckdb/blob/c3bea7d613bd28a9ef7408b12d55e2134ba2e83a/api_spec/VERSIONING.md)
define stable, deprecated, unstable, and removed lifecycle states. Headers
default to the newest specified version. To use unstable declarations, enable
them explicitly and target the newest API. Extension headers use versioned
function tables. Ordinary clients link exported functions.

## Pin updates

`dev/update-duckdb.sh` pins a release tag. It resolves the tag to a full commit
SHA before it downloads files. It replaces the client headers, the V2 extension
header, and the upstream license. It writes new digests to
`vendor/upstream.sha256`, `native.sha256` (library and CLI archives), and
`vendor/duckdb-api.json`. Regenerate with the pinned Nix toolchain and review
the diff:

```sh
dev/update-duckdb.sh v2.1.0
nix-shell dev/nix/generate.nix --run 'dev/bindings/generate-bindings.sh'
git diff
```

`generate-bindings.sh` checks the vendored files against
`vendor/upstream.sha256` before it runs. CI repeats this check.

The current pin names a commit before its release. Upstream has not published
v2.1.0 yet, so no release archives exist. `native.sha256` still lists the
2.0.1 archives. Thus the `Setup.hs` download, `dev/fetch-duckdb.sh`, and Docker
do not work. The `release` job of `.github/workflows/generate-bindings.yml`
fails, and each other CI job needs it. The Nix build works, because it builds
the pinned commit. After the upstream release, run
`dev/update-duckdb.sh v2.1.0`, regenerate as above, and review the diff. The
`release` job then passes.

Then do these steps:

1. Review signature, enum, callback, and ownership changes. Update the
   function counts in this document.
2. Keep untested platforms out of `duckdb-ffi/native.sha256`.
3. Update `DUCKDB_TEST_VERSION` in the CI workflow and the Dockerfile. Nix
   reads its source pin and version from `vendor/duckdb-api.json`.
4. Run the full suites, the leak suite, and Haddock on all supported compilers.
   Rebuild loadable extensions, because V2 has no cross-version ABI guarantee.
5. Build source archives with `cabal sdist all`. Check that they contain the
   generated modules, C checks, client headers, license, and manifest.
6. Release with `dev/release.sh`. See [CONTRIBUTING.md](../CONTRIBUTING.md).

## Native runtime

`duckdb-ffi/native.sha256` pins the official shared-library archives.
`Setup.hs` downloads the pinned archive by default. `dev/fetch-duckdb.sh`
downloads the same archive for `-fsystemlib` builds. It checks the archive digest and
requires the release headers to be identical to the vendored headers.

```sh
dev/fetch-duckdb.sh /tmp/duckdb-2.1-native
cabal build all -fsystemlib --extra-lib-dirs=/tmp/duckdb-2.1-native/native
DUCKDB_TEST_VERSION=2.1.0 cabal test all -fsystemlib --extra-lib-dirs=/tmp/duckdb-2.1-native/native --test-show-details=direct
```

The `bindings` job of `.github/workflows/bindings.yml` and Docker use the
release archives. Nix builds the same source pin with explicit version 2.1.0:

```sh
nix-build dev/nix/ci.nix --no-out-link
docker build --tag duckdb-haskell:2.1 .
```

These commands build local artifacts without uploading or deploying them.

## Feature coverage

The SQL feature list follows the [DuckDB 2.0 announcement](https://duckdb.org/2026/10/21/announcing-duckdb-200).
The C API list follows the pinned headers. SQL support depends on the native
build and its installed extensions.

| Feature | Access from this repository |
| --- | --- |
| Triggers, DML in CTEs, nested schemas, NEAREST joins, variables, JSON mutation, recursive CTE additions | `query` and `execute` |
| PEG parser and lambda syntax changes | `query` and `execute`. Client SQL needs `SELECT`; bare expression statements use the CLI's shell grammar. |
| Quack, CONNECT, remote pushdown | SQL with the required extensions |
| VARIANT and GEOMETRY | V2 binding and decoding, `duckdb_v2_value_variant_to_value`, native casts, and geometry codecs |
| GEOGRAPHY (DuckDB 2.1) | `RawGeography`, native casts, and geometry codecs |
| Nanosecond TIMESTAMPTZ | V2 value access and typed conversion |
| Asynchronous I/O, storage format 2.0, query optimizations | The native engine through SQL |
| Timezones, collations, extension repositories | SQL. `createCollation` registers a collation from a Haskell function. |
| Environment, instances, connections, attachment options, schemas, catalog | `duckdb-simple`, `Config`, `Catalog`, and raw V2 |
| SQL tokenization, statements, prepared statements, expressions, result cursors, Arrow results and streams | `Tokenizer`, query and streaming APIs, `Arrow`, and raw V2 expression operations |
| Values, logical and custom types, vectors, data chunks, arenas, column collections | Typed conversions, `LogicalRep`, `V2.LogicalRep`, `Registration`, and raw V2 vector operations |
| Scalar, aggregate, table, cast, and COPY functions and signatures | Typed `Function` and `Copy` registrations, `V2.Registration` and `V2.Copy` callbacks, and raw V2. Managed `WithStats` registrations report guaranteed result nullability to the optimizer; see [optimizer statistics](../duckdb-simple/README.md#optimizer-statistics). |
| Table in-out functions (DuckDB 2.1) | `createTableInOutFunction` and `V2.Registration.registerTableInOutFunction` |
| Secrets and the instance object cache (DuckDB 2.1) | `Secret` and `ObjectCache` |
| Multi-file functions, table partitioning, batch claiming | `Copy.registerMultiFileFunction`, `V2.Copy`, and `V2.Registration.TableCallbacks` |
| Replacement scans, file systems, logging, extension entry points | Typed `Registration`, `V2.Registration`, `FileSystem`, `Logging`, `V2.Logging`, and `Extension`. V2 has no custom file-system registration. See [the extension recipe](../dev/extensions/README.md). |
| Custom options, macro and pragma functions, function documentation, query profiles | `Config`, `V2.Config`, `Extension`, `V2.Registration`, `Pragma`, `V2.Pragma`, `V2.FunctionDocs`, and `QueryMetrics` |

Appender access uses the retained API.

## Remote tests

The optional `duckdb-simple-quack-test` suite requires compatible local
`httpfs` and Quack artifacts. Their version and platform must match the
selected native library. The suite checks authentication, server-visible
writes, bound queries, streaming, and nanosecond timestamps. It fails if
either path is missing. Run it with:

```sh
cabal build duckdb-simple:duckdb-simple-quack-test -fquack-tests -fsystemlib --extra-lib-dirs=/absolute/path/to/native
DUCKDB_HTTPFS_EXTENSION=/absolute/path/to/httpfs.duckdb_extension \
DUCKDB_QUACK_EXTENSION=/absolute/path/to/quack.duckdb_extension \
cabal test duckdb-simple:duckdb-simple-quack-test -fquack-tests -fsystemlib --extra-lib-dirs=/absolute/path/to/native --test-show-details=direct
```
