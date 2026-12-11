# Changelog

See [MIGRATION.md](https://github.com/Tritlo/duckdb-haskell/blob/main/MIGRATION.md)
for the upgrade instructions.

## 1.1.0.0

- Use DuckDB 2.1.0 and `duckdb-ffi` 2.1.0.x. Rebuild loadable extensions for
  this native release.
- The native string helpers of `Database.DuckDB.Simple.V2.Registration` take
  and give a pointer and a byte length, as the V2 API now does: `withText`
  lends a `ConstPtr CChar` and a `DuckDBIdx`, `readText` copies them, and
  `outputText` reads a text output. `withIdentifier` and `readIdentifier` are
  removed, because DuckDB removed the identifier type. Use `withText` and
  `outputText`.
- The scan callbacks of `TableCallbacks` and `CopyFromCallbacks` keep their
  field names. Their info handles are the data source handles of DuckDB 2.1,
  for example `DuckDBV2DataSourceExecInfoHandle`, and their accessors are
  `c_duckdb_v2_data_source_*`. The library registers them on a data source.
- `registerCast` and `registerCastWith` pass the cast mode and scalar exec
  info to the callback. `registerCastWith` takes the source type, target type,
  and optional implicit cast cost.
- Read VARIANT values with `duckdb_v2_value_variant_to_value`. The reader runs
  no SQL and needs no helper connection or private instance, so session
  settings and macros do not change a read. The `Variant` payload keeps its
  form. DuckDB 2.1 converts a VARIANT of at most 127 nested levels below its
  root, and raises an Invalid Input Error for a deeper value.
- Add `Database.DuckDB.Simple.ObjectCache`. `cachedObject` keeps a Haskell
  value in the object cache of an instance, by type and key, and runs its
  action one time for each key.
- Add `Database.DuckDB.Simple.Secret`. `createSecret`, `getSecret`, and
  `lookupSecret` create and read DuckDB secrets. `registerSecretType` defines
  a secret type whose `CREATE SECRET` runs a Haskell function.
- Add table in-out functions. `createTableInOutFunction` registers a typed
  function that takes a table, as in `f((SELECT ...))`, and gives result rows
  for each of its rows. `Database.DuckDB.Simple.V2.Registration` adds
  `OperatorCallbacks` and `registerTableInOutFunction` for the native operator.
- Add `createCollation` to `Database.DuckDB.Simple`, `Function`, and
  `Extension`. It registers a Haskell function from text to text as a
  collation, which `COLLATE name` uses to compare and sort text.
- Add `profilingInformation` to `Database.DuckDB.Simple.QueryMetrics`. It
  renders the last profile as the profiler of DuckDB prints it, for example as
  JSON or as a query tree.
- `TableCallbacks` has two optional fields: `tableToStringCallback` reports
  the key-value pairs that EXPLAIN shows for the scan, and
  `tableMetricsCallback` reports the operator metrics of the scan.
- The width and scale of `LogicalTypeDecimal` and `DecimalValue` are
  `Word32`. DuckDB 2.1 accepts a DECIMAL wider than 38 digits and stores it as
  a BIGNUM. Such a value reads and binds exactly.
- `logicalTypeSQL` gives a collated VARCHAR as DuckDB 2.1 does, for example
  `VARCHAR('nocase')`, and quotes the four new keywords of DuckDB 2.1.
- Read and bind the GEOGRAPHY type of DuckDB 2.1. `RawGeography` in
  `Database.DuckDB.Simple.Geometry` holds the WKB bytes and the CRS, and
  `fromRawGeography` and `toRawGeography` convert it to and from `G.Geometry`.
  The new constructors are `FieldGeography`, `LogicalTypeGeography`, and
  `LogicalTypeIdGeography`. GEOGRAPHY follows the rules of GEOMETRY for CRS
  labels, composite values, and VARIANT payloads. A GEOGRAPHY column does not
  read as `RawGeometry` or `G.Geometry`, and a GEOMETRY column does not read as
  `RawGeography`. An exhaustive match on `FieldValue`, `LogicalTypeRep`, or
  `LogicalTypeId` needs the new cases.

## 1.0.1.0

- Read and bind SQL `TYPE` values as `LogicalTypeRep`. This includes the
  column metadata returned by `COPY ... TO (RETURN_COLUMN_TYPES)`. Reads
  through `FieldValue` return the new `FieldType` constructor.
- Add managed optimizer-statistics callbacks with
  `registerScalarFunctionWithStats`, `registerAggregateFunctionWithStats`, and
  `registerTableFunctionWithStats` in `Database.DuckDB.Simple.V2.Registration`.
  They let the planner use guaranteed nullability facts. Existing registration
  functions and callback records keep their types and constructors.
- Use DuckDB 2.0.1 and `duckdb-ffi` 2.0.1.x. Rebuild loadable extensions
  for this native release.
- Parse errors in user SQL follow the connection's transaction invalidation
  policy. Under `ALL_ERRORS_INVALIDATE_TRANSACTION`, roll back the transaction
  after a syntax error.
- Accept the wider finite timestamp range in DuckDB 2.0.1 and match its
  rounding when reading wide, scale-zero DECIMAL values as floating point.
- Accept the new `logging_sink` setting when opening a connection with configuration.
- Binding a `BigNum` uses DuckDB's corrected integer casts. A negative BIGNUM
  cast to an unsigned integer now raises a conversion error.

## 1.0.0.0

- Target DuckDB 2.0 with `duckdb-ffi` 2.0.0.x. The backend uses the
  generated V2 C API. Upstream marks the V2 API as unstable ("The C API v2 is
  not yet stable. Its interface may change in upcoming releases."), so this
  release requires exactly DuckDB 2.0.0. The dependency bound excludes a
  `duckdb-ffi` release for a later DuckDB version. Creating an
  environment raises `SQLError` for another library version. Use the earlier
  release with DuckDB 1.5.
- Require `base` 4.18 or later, that is GHC 9.6 or later. Version 0.3 accepted
  `base` 4.14.
- Raw handles, callback handles, and the error codes of raw calls use V2
  types. `sqlErrorType` is `Maybe ErrorType`. See MIGRATION.md.
- Add `Database.DuckDB.Simple.Extension` for loadable Haskell extensions.
  Enable the `extension` flags of both packages. See `dev/extensions/`.
- `SQLError` has a fourth field, `sqlErrorBody`: the text of a native error
  without the prefix of its type, and `Nothing` for an error of the library.
  Code that builds or matches an `SQLError` by position does not compile. See
  MIGRATION.md.
- An `SQLError` with a type keeps that type when it leaves a Haskell callback.
  The outer statement fails with that type, and its text has one prefix, for example
  `Conversion Error: ...` for a failed query in a scalar function. A failed cast
  gives `ErrorTypeMismatch`. Sixteen types give `ErrorInputInvalid` and the text
  `Invalid Input Error: ` followed by the exception message. An `SQLError`
  with no type and each other exception give the same result. The "Errors"
  section of README.md lists those types and the reasons. When a callback error
  fails a statement in an explicit transaction, DuckDB invalidates that transaction, and
  COMMIT then stores none of its rows, also under the DuckDB setting
  `SYNTACTIC_ERRORS_DO_NOT_INVALIDATE`.
- Add shared environments and instances, attachment management, option
  discovery, table descriptions, SQL tokenization, and positioned file I/O.
- `listConfigFlags` takes a `Connection`. It lists that connection's database
  options, including custom options. See MIGRATION.md.
- `deleteFunction` reads the name with the rules of DuckDB for a qualified
  name, so a part in double quotes can contain a dot. See MIGRATION.md.
- `ConfigValue.configValueText` is `Maybe Text`, and `Nothing` for an option
  with a NULL value. Version 0.3 stopped the process for such an option. See
  MIGRATION.md.
- A `Day` outside the range of DuckDB, from -5877641-06-25 to 5881580-07-10, and
  a `LocalTime` or a `UTCTime` outside the range from -290308-12-22 00:00:00 to
  294247-01-10 04:00:54.775806, in the notation of `Data.Time`, raise an
  `SQLError` of the type `ErrorTypeConversion` when they bind. For a target of
  the type TIMESTAMP_NS or TIMESTAMPTZ_NS, a value outside the smaller range of
  that type gets the same type, from the library or from DuckDB by its position.
  Version 0.3 bound some of these values and raised an `IOException` for the
  others. See MIGRATION.md.
- Add typed configuration values and defaults, managed log sinks, macro
  registration, function documentation, query metrics, and file path
  operations. Expose table bind metadata for multi-file readers.
- Add typed registrations. Their signatures have no native handle.
  `Database.DuckDB.Simple.Function` has `createAggregate`,
  `createTableFunction`, and the row class `TypedRow`. `Database.DuckDB.Simple`
  exports the two functions, `Aggregate`, and `TypedRow`. There is no typed
  cast: the README section "Typed registration" tells why.
- A cast that `registerCast` registers does not change a value that the
  library reads or binds, on a connection and in the callbacks of an extension
  (see the README). An exception in the callback of `registerCast` gives an
  `SQLError` of the type `ErrorTypeMismatch`, and `TRY(CAST(...))` raises the
  error. The section Errors of the README tells why.
- `createAggregate` registers a Haskell fold with initial state, step,
  combine, and result functions. Its result needs a static SQL declaration
  and a `ToDuckValue` encoder that works with an instance factory. Examples
  include nullable GEOMETRY, VARIANT, and records through `ViaDuckDB`.
- `V2.Registration.registerAggregateFunctionWithCleanup` runs a cleanup
  action when DuckDB releases the last reference to the aggregate's callbacks.
- `createTableFunction` registers a Haskell function that gives the rows of a
  table function as a list. DuckDB reads the list one chunk at a time. It reads
  only the columns that the query uses, and the first column for a query such
  as `SELECT count(*)`. The library does not evaluate the other columns of a
  row, but it evaluates each strict field of each row that it writes.
- `DuckDBColumnType` has the method `duckdbTypeDeclaration`. It gives the SQL
  type that a typed table function and a typed aggregate function declare. A
  record or a sum type gets `ToDuckValue` and a STRUCT or UNION declaration
  through `ViaDuckDB`. `StructValue`, `TupleValue`, and `UnionValue` have no
  declaration, and the registration raises an error for them. A
  `SizedArray n a` declares the ARRAY of size `n`. DuckDB casts a LIST of the
  same length to it with no error.
  `Database.DuckDB.Simple.LogicalRep` exports `TypeDeclaration`.
- `SizedArray n a` is new, and it replaces the instances of `Array Int a`: an
  `Array Int a` of exactly `n` values, with the bounds `(0, n - 1)`.
  `sizedArray` makes one from an `Array` with any bounds, `sizedArrayFromList`
  from a list, and `sizedArrayToArray` gives the `Array`. It binds as an ARRAY
  of size `n`, a typed registration declares that type, also for a field of a
  record through `ViaDuckDB`, and it reads an ARRAY and a LIST of `n` elements.
  A value of another length gives an `Incompatible` conversion error,
  reported as `SQLError` by the query APIs. `Array Int a` has no
  `ToField`, `FromField`, `DuckDBColumnType`, `ToDuckValue`, or `DuckValue`
  instance. A list reads an ARRAY of each size, and a `FieldArray` is an ARRAY
  value that a program builds at run time. See MIGRATION.md.
- An ARRAY parameter with more than 100000 elements, the largest ARRAY of
  DuckDB, raises an `SQLError` of the type `ErrorInputInvalid`, as an empty
  ARRAY parameter does.
- An argument of `createFunction` can have each type with `FromField` and
  `DuckDBColumnType`, for example a record through `ViaDuckDB`, a list, a `Map`,
  or a newtype with its own column type name. `FunctionArg` is gone.
  Arguments use the same conversion as query results, including nested values.
- A result of `createFunction` can have each type with `ToDuckValue`. Its SQL
  type is the `duckdbTypeDeclaration` of the type: an `Int16` result is
  SMALLINT, a `Word16` result is USMALLINT, and a `Float` result is FLOAT, in
  place of BIGINT and DOUBLE. `ScalarType` is gone, and `FunctionResult` has an
  instance for each type with `ToDuckValue`.
- `Database.DuckDB.Simple.Registration` has `TypeDeclaration`, `parameter`,
  `defaultValue`, `registerCustomType`, and typed replacement scans.
  `registerReplacementScan` and `registerInstanceReplacementScan` give the
  parts of an unknown table name to a Haskell function. The function can return
  a SELECT statement that DuckDB reads instead.
- Add `registerCopyFromFunction`, `registerCopyFunction` with the record
  `CopyTo`, `CopyFromInfo`, and `registerMultiFileFunction` to
  `Database.DuckDB.Simple.Copy`. `registerCopyFromFunction` registers a COPY
  FROM side that gives a list of typed rows. `registerCopyFunction` registers a
  COPY TO side and a COPY FROM side under one name. DuckDB keeps the first
  registration of a format name and ignores a later one. Thus a format with two
  directions needs `registerCopyFunction`.
- Add `Database.DuckDB.Simple.Pragma`. `registerPragmaFunction` takes a typed
  callback `PragmaCallback args`. The callback gets the arguments of the call
  as a `FromRow` row.
- Add custom options to `Database.DuckDB.Simple.Config`. `customOptionUpdate`
  is a function that gets the new value as a `FieldValue`. An exception in the
  function rejects the value.
- `Database.DuckDB.Simple.Extension` has the same typed registrations for a
  loadable extension: `createAggregate`, `createTableFunction`,
  `registerReplacementScan`, `registerCustomType`,
  `registerMultiFileFunction`, `registerCopyToFunction`,
  `registerCopyFromFunction`, `registerCopyFunction`,
  `registerPragmaFunction`, and `registerCustomOption`.
- A typed registration has more overhead for each row than raw vector access.
  Use the V2 modules for speed, projection and filter pushdown,
  parallel table scans, and scalar functions with a bind callback or variadic
  parameters.
- Add `SettingScope`, `LogLevel`, `LogScope`, `TokenType`, `MacroFunctionType`,
  `ErrorType`, and `LogicalTypeId`. The configuration, logging, tokenizer,
  macro, error, and logical type APIs use these types instead of the generated
  V2 enum types, so a later C API version does not change these APIs. The file
  system API uses `FileFlag` and the opaque `FileHandle` instead of the
  generated V2 types. `ToDuckValue.toDuckValue` uses the synonyms
  `ValueFactory` and `NativeValue` for the two native handles in its signature.
- The functions with native handles are in modules with `V2` in the name.
  `Database.DuckDB.Simple.V2.Registration` has the scalar, aggregate, table,
  and cast registrations and the replacement scans with native callbacks. It
  also has `registerMacroFunctionWith`, which gives the native macro builder to
  an action. It takes the `RegistrationTarget` from
  `Extension.extensionTarget`. `Database.DuckDB.Simple.V2.Copy` has the native
  COPY callback interface: `CopyToCallbacks`, `CopyFromCallbacks`, the raw
  `registerCopyFunction`, `registerCopyFunctionWith`,
  `registerCopyToCallbacks`, `registerCopyFromCallbacks`, and
  `registerMultiFileFunctionWith`. `Database.DuckDB.Simple.V2.Pragma` has the
  pragma callbacks with native handles. `Database.DuckDB.Simple.V2.Config` has
  `registerCustomOptionWith`. `Database.DuckDB.Simple.V2.FunctionDocs` has
  `setFunctionDocs`. `Database.DuckDB.Simple.V2.Logging` has `logMessage`,
  which writes a message through the context of a native callback.
  `Database.DuckDB.Simple.V2.LogicalRep` has `logicalTypeToRep`,
  `logicalTypeFromRep`, `logicalTypeFromRepWith`, and `destroyLogicalType`.
- Keep statements alive while reading cached schemas for column metadata and
  parameter types. `Internal.withStatementSchemas` scopes these borrowed handles.
- Release acquired native handles if evaluation of a lazy input list fails.
- Mask native parameter cleanup so cancellation cannot skip releases.
- Read LIST, ARRAY, and MAP elements with a constant stack. Keep native reads in
  element order.
- Read VARIANT metadata from its result vector. Construct VARIANT types by name.
  Read singleton INT64 and UINT64 cast payloads with native getters.
- `Database.DuckDB.Simple.Internal` changes. It re-exports the native helper
  layer. It no longer exports `toSQLError`, `fetchPrepareError`,
  `fetchResultError`, `throwResultError`, `mkExecuteError`,
  `throwRegistrationError`, `withClientContext`, and `destroyClientContext`.
  `Connection` adds `connectionInstance`, `connectionLock`,
  `connectionWindow`, and `connectionOptions`. `ConnectionOpen` has no
  `connectionDatabase` and adds `connectionStatements` and
  `connectionReleaseParent`. `Statement` adds `statementArrowResult`,
  `statementBindings`, `statementParameterNames`, and
  `statementParameterTypes`.
  `StatementOpen` adds `statementParsed` and `statementSchemaCache`.
  `StatementStream` has no `statementStreamMode` and adds
  `statementStreamPendingChunks`. `StatementStreamColumn` has no
  `statementStreamColumnType` and adds `statementStreamColumnTree`.
- The SQL error of a failed Haskell callback has the plain message of the
  exception. Version 0.3 gave `user error (...)` for a `userError` and the
  Haskell record for an `SQLError`.
  The error of an argument that does not convert names the argument (`arg0`,
  `arg1`, and so on). Its text has one form for scalar functions, table
  functions, and aggregate functions, for example
  `cannot convert argument arg0 from VARCHAR to Int64`. A table function and an
  aggregate function put their name before it:
  `duckdb-simple: NAME: cannot convert argument ...`.
- Add scoped named collection inputs and prepared dynamic PIVOT with a deferred
  output schema. Prepared dynamic PIVOT cannot have parameters.
- Rename `Database.DuckDB.Simple.Deprecated.Streaming` to
  `Database.DuckDB.Simple.Streaming`.
- Export Arrow release helpers from `Database.DuckDB.Simple.Arrow`.
- A DuckDB callback that waits for the lock of a connection waits at most the
  time limit of that connection. Add `connectionCallbackLockWait` to
  `ConnectionOptions`, in microseconds, with the default
  `defaultCallbackLockWait` (10 seconds). `Nothing` sets no time limit, and the
  open rejects a negative time limit. A statement of a callback on the
  connection that runs the callback thus raises an `SQLError` of the type
  `ErrorResourceInUse` after the time limit. For most callbacks, the outer
  statement then fails. The README gives the cases that the time limit does
  not cover.
- The README and the module header of `Database.DuckDB.Simple.Function` say that
  a program that registers a callback must be linked with `-threaded`. DuckDB
  can call a callback from several threads at the same time, and without
  `-threaded` such a program can crash. Version 0.3 needed `-threaded` in the
  same way, and its README named it only for prompt cancellation. A program
  that is not linked with `-threaded` now gets an `SQLError` of the type
  `ErrorInputInvalid` when it registers a callback for a database with the
  DuckDB setting `threads` above 1. COPY format callbacks and log sinks
  require `-threaded` even when `threads` is 1: DuckDB can call them on its
  asynchronous workers. For other registrations the library reads the setting
  at registration and cannot detect a later `SET threads`.
- Add `connectionAggregateStripes` to `ConnectionOptions`. It sets the number
  of stripes in the state table of each typed aggregate that `createAggregate`
  registers through the connection. The
  default is `defaultAggregateStripes` (64). The open rejects a number that is
  not positive. A registration on an extension uses the default.
- Add `connectionArrowBatchSize` to `ConnectionOptions`. It sets the largest
  number of rows in one Arrow array of an Arrow fold on the connection. The
  default is `defaultArrowBatchSize` (2048 rows). The open rejects a value that
  is not positive.
- The library decodes the message of a native error with replacement
  characters. Thus `show` of such an `SQLError` does not raise for a text that
  is not valid UTF-8. Version 0.3 decoded the text with `decodeUtf8`, which
  raises for such a text.
- While an explicit stream is incomplete, DuckDB rejects other statements on
  its connection. Closing an incomplete stream aborts its statement.
- Each connection serializes statement preparation, its open native result,
  and each fetch of an explicit stream. Threads that share a connection wait
  for each other in the default query functions. Serialize transactions and
  explicit streams in the application.
- `query_` and `execute_` parse all statements before they run any.
- An INSERT, UPDATE, or DELETE without RETURNING gives one row with the number
  of changed rows in each function that reads rows, also in `fold`, `nextRow`,
  and the same functions of `Database.DuckDB.Simple.Streaming`.
- Decode and bind TUPLE values with `TupleValue`, `FieldTuple`, and
  `LogicalTypeTuple`.
- Preserve composite VARCHAR collations with `LogicalTypeCollatedVarchar`.
- Keep the alias of a type with `LogicalTypeAlias`, at each depth. A
  `ColumnDescription` of a JSON column gives
  `LogicalTypeAlias "JSON" (LogicalTypeScalar LogicalTypeIdVarchar)`, and a
  column of a type from `registerCustomType` gives the name of the type.
  `logicalTypeFromRep` creates the alias type, so a `DuckValue` field can
  declare JSON in a typed registration and in a parameter. The type fields of
  a STRUCT, TUPLE, or UNION value keep the alias, so a value that a query reads
  binds again with its type. The readers and the binding of parameters convert
  with the base type. A column of a type from `CREATE TYPE name AS base` has the
  base type and no alias.
- `logicalTypeToRep` takes a factory before the logical type handle. Keep the
  factory valid throughout the conversion. The returned `LogicalTypeRep` is
  pure and remains valid after the factory closes. The function does not
  destroy the logical type handle. See MIGRATION.md.
- Decoders and field metadata use `Conversion a` with explicit IO. `Field`
  loses its `Eq` and `Show` instances. Native field metadata expires with its
  query result or callback scope. See the
  [source migration](https://github.com/Tritlo/duckdb-haskell/blob/main/MIGRATION.md#duckdb-simple-03-to-10)
  for changed signatures and instances, and
  [Decoding rows](https://github.com/Tritlo/duckdb-haskell/blob/main/duckdb-simple/README.md#decoding-rows) for conversion and metadata rules.
- Read errors name the type of the column with `logicalTypeSQL`, the type
  text of DuckDB, for example DECIMAL(18,2), TIMESTAMP_NS, ENUM('a', 'b'), or
  JSON. For a VARIANT column, they name the type of the stored value in the
  same text, for example TIMESTAMP WITH TIME ZONE. The bind errors
  `cannot encode a value of type ... as ...` and
  `unsupported scalar conversion for ... from a value of type ...` name each
  type in the same text.
- Decode nanosecond timezone timestamps in results and VARIANT values.
- Preserve the digits below a microsecond of a `TimeOfDay`, a `LocalTime`, and
  a `UTCTime`, and of their `Unbounded` forms, for a nanosecond parameter
  (`TIME_NS`, `TIMESTAMP_NS`, or `TIMESTAMPTZ_NS`), also in collections,
  STRUCTs, MAPs, and UNIONs. For a `VARIANT` parameter, one such value keeps
  them when it fits the range of the nanosecond type, but the elements of a
  list, a `SizedArray`, or a `Map` of such values get the microsecond value (see
  the entry on `VARIANT` parameters below). Only a value with such digits
  reads the parameter type. Each other parameter gets the microsecond value,
  as for the SQL literal. An explicit cast such as `?::TIMESTAMP_NS` makes a
  nanosecond parameter, so for a `TIMESTAMP` column DuckDB rounds the value to
  the microsecond, where a plain `?` cuts the digits. Version 0.3 bound the
  microsecond value for each parameter.
- Decode VARIANT values through public V2 operations. Object keys use DuckDB's
  lexicographic order.
- Allow a VARIANT object to contain an empty key with other named keys.
  Version 0.3 rejected such an object.
- A `Variant` parameter with a UNION, a MAP, an ENUM, or a GEOMETRY with a CRS
  in its payload, at any depth, raises `SQLError` with the type
  `ErrorInputInvalid`. The error gives the reason: a VARIANT keeps only the
  member value of a UNION, stores a MAP as a list of key and value objects,
  stores an ENUM as its text, and does not keep the CRS of a GEOMETRY. Version
  0.3 bound a UNION payload with no error.
- Read GEOMETRY results through a native cast to BLOB. DuckDB 2.0 rejects WKB
  with mixed Z/M member layouts.
- `ToDuckValue.toDuckValue`, `logicalTypeFromRep`, and `logicalTypeFromRepWith`
  take a V2 factory. Composite parameters keep GEOMETRY CRS metadata, including
  unknown custom labels resolved through SQL on a helper connection.
- `logicalTypeFromRep` creates a VARIANT type, and a GEOMETRY type with a CRS
  that DuckDB recognizes. Version 0.3 raised an error for VARIANT and created
  GEOMETRY without the CRS.
- Add a `ToDuckValue` instance for `Variant`. Version 0.3 had none.
- A composite parameter that the native value constructor rejects raises an
  `SQLError`. For example, a STRUCT parameter with a MAP field that has a NULL
  key raises an `SQLError` with the type `ErrorInputInvalid`. Version 0.3
  raised an `IOException`.
- Remove `connectionGeometryCRS` from `ConnectionOptions` and `withTypeCache`
  from `Database.DuckDB.Simple.Internal`. Remove the field
  from record construction and updates, or its argument from positional
  construction and patterns. Parameters construct recognized CRS names and full
  definitions directly. Unknown custom labels use a helper SQL query on demand,
  including in nested types, typed NULLs, empty collections, and inactive UNION
  members. The library does not keep a permanent cache of custom CRS types.
  Blank labels and labels with NUL fail when used by a parameter, not when the
  connection opens. Query reads retain custom labels. Typed registrations and
  direct `logicalTypeFromRep` calls still require a recognized CRS or a full
  definition.
- The library builds a UNION parameter in a one-row UNION vector, because the
  V2 API has no UNION value constructor. This requires flat child vectors.
  DuckDB 2.0.0 supplies them in a new vector, but its header does not guarantee
  this.
- A STRUCT, TUPLE, or UNION parameter binds a `FieldGeometry` value as a
  GEOMETRY with the same WKB bytes and CRS, through DuckDB's cast from BLOB.
  A value whose CRS is not the CRS of its declared type raises `SQLError` with
  the type `ErrorInputInvalid`. A `Variant` parameter binds a `FieldGeometry`
  value without a CRS. One with a CRS raises `SQLError`, because a VARIANT does
  not keep the CRS. Version 0.3 raised an error for each such value, because
  DuckDB 1.5 has no cast from BLOB to GEOMETRY.
- Add a `ToField` instance for `RawGeometry`. It binds as a GEOMETRY with the
  same WKB bytes and its own CRS. DuckDB casts it to the type of the parameter,
  as in SQL text. A value without a CRS takes the CRS of the target. A target
  without a CRS removes the CRS. A target with another CRS raises `SQLError`.
  Version 0.3 had only a `FromField` instance for `RawGeometry`. A
  `SizedArray`, a list, or a typed row cannot hold a `RawGeometry`.
- An empty ARRAY parameter, a `SizedArray` of size 0 or a `FieldArray` with no
  element, raises `SQLError`. Version 0.3 bound an empty `Array` of scalar
  elements. Bind an empty list for an empty LIST.
- `TimeWithZone` holds the offset in seconds east of UTC, as a TIMETZ stores it.
  The field `timeWithZoneZone :: TimeZone` of version 0.3 is now
  `timeWithZoneOffsetSeconds :: Int32`. `timeWithZone` and `timeWithZoneZone`
  convert from and to a `TimeZone`. A TIMETZ with an offset that has seconds,
  for example `12:00:00+01:00:30`, now reads. Version 0.3 raised an error for
  it. Update code that uses the old field. See MIGRATION.md.
- Add `ToField` instances for `IntervalValue`, `TimeWithZone`, and
  `DecimalValue`, and `ToDuckValue` instances for `IntervalValue` and
  `TimeWithZone`. An `IntervalValue` binds as an INTERVAL and a `TimeWithZone`
  as a TIMETZ, also in a `SizedArray`, a list, or a typed row. A `TimeWithZone`
  reads back equal to the bound value, except that a time loses its digits
  below one microsecond. An offset outside -15:59:59 to +15:59:59 raises an
  error. A `DecimalValue` binds as a DECIMAL with its own width and scale. A
  `SizedArray`, a list, or a typed row cannot hold a `DecimalValue`. Version 0.3
  had only `FromField` instances for these types.
- Add `ToField` and `ToDuckValue` instances for `Map`. A `Map` binds as a MAP
  value with its pairs in ascending key order. The keys and the values follow
  the element rules of a list, and an empty `Map` binds as an empty MAP of its
  key and value types. Version 0.3 had only a `FromField` instance for `Map`.
- Add `ToField` and `ToDuckValue` instances for lists. A list binds as a LIST
  value with the element rules of a `SizedArray`, and an empty list binds as an
  empty LIST of its element type (for an empty list of `Integer` or `Natural`
  values, see the entry on `Integer` parameters). A `String` stays one VARCHAR
  parameter, and a list as a row is still a row of parameters, so a list
  parameter is `Only [..]`. Version 0.3 had no `ToField` instance for lists.
- Each input check of the library raises `SQLError` with the type
  `ErrorInputInvalid`: a parameter value that does not fit its type (for example
  a `BitString` with bad padding, a `UnionValue` with a tag out of range, or an
  empty `SizedArray`), a logical type with a NUL in a name or a bad DECIMAL
  width, a CRS name that DuckDB does not keep, a NUL in a database path, an
  alias, an attach option, a configuration, a query, or a parameter name, a NUL
  in a file path, a negative file offset or read size, a file range outside
  `Int64`, a bad `ConnectionOptions` field, SQL text with no statement or with
  more than one statement, a parameter index out of bounds, a column index of
  `columnName` out of bounds, a bad name or argument of a registration, a
  catalog lookup, a configuration option, or a log sink, and the column count of a
  COPY FROM table. An error about a statement has
  the query of the statement, and each other error has no query. A value outside
  the range of its SQL type raises `SQLError` with the type
  `ErrorTypeConversion` when it binds, the type of the "Conversion Error" that
  DuckDB raises for the same value in SQL: a date or a timestamp outside the
  range of DuckDB, an integer outside the range of its parameter type or its
  declared type, a nanosecond timestamp outside its storage or at an infinity
  value as a STRUCT field, a TUPLE element, a UNION member, or an element of a
  list, a `SizedArray`, or a `Map`, a `FieldHugeInt` or a `FieldUHugeInt`
  outside its type, a TIMETZ offset outside -57599 to 57599 seconds, a time of
  day that is not a TIME value (a field outside its own range, or a time after
  24:00:00), an ENUM label that is not in the dictionary of its type, and a
  `DecimalValue` that its width cannot hold. For such a nanosecond timestamp in
  the range of DuckDB, for example in the year 2300, as a TIMESTAMP_NS or
  TIMESTAMPTZ_NS parameter, DuckDB raises its own error, of the same type. A
  `LocalTime` or a `UTCTime` (in UTC) from 2262-04-11 23:47:16.854775807 to
  23:47:16.854775999 gets the error of the library in each position. A value of
  the wrong shape or type keeps `ErrorInputInvalid`, also where DuckDB gives
  another type for the same input, for example a UNION tag that is not a member,
  a leaf built from another type, a STRUCT field that does not match its type,
  or a blank GEOMETRY CRS label. A parameter count or a parameter name that does not match
  the query keeps its `FormatError`. A check in a callback fails the outer
  statement with the type of the check: such a value as the result of a typed
  function or a row of a typed table function gives `ErrorTypeConversion` and
  the text `Conversion Error: duckdb-simple: ...`. Version 0.3 raised an
  `IOException` for the checks of parameter values, logical types, and CRS
  names. The error for a scalar value that does not match its declared type
  names the SQL type, for example `"NULL"` in place of `LogicalTypeIdSQLNull`.
- A check of the state of the library, or of a vector, a type, or a value that
  DuckDB gave, raises `SQLError` with the type `ErrorRuntimeInternal`. Such an
  error means a defect of the library or of DuckDB. When a statement raises it,
  it has the query of the statement, as each other `SQLError` of a statement
  has. Inside a callback, the statement that runs the callback fails instead,
  with an `SQLError` of the type `ErrorInputInvalid` and the text "Invalid Input
  Error: duckdb-simple: ...", because a callback does not pass the type
  `ErrorRuntimeInternal` (a cast gives `ErrorTypeMismatch`). The use of a closed
  environment, instance, connection, or statement, a DuckDB library
  of another version, and a callback state read with the wrong type are not
  internal checks; they raise an `SQLError` with no type. Version 0.3 raised an
  `IOException` (a `userError`) or an `ErrorCall` for the internal checks, for
  example for a UNION tag outside the members of a result vector.
- A `TimeOfDay`, a `LocalTime`, or a `UTCTime` with digits below a microsecond,
  and a `FieldTime`, a `FieldTimestamp`, or a `FieldTimestampTZ` with such
  digits, binds with the nanosecond type for a nanosecond parameter, and for a
  `VARIANT` parameter when it fits the range of that type, so the VARIANT keeps
  the digits. A value with no such digits binds as before, with no read of the
  parameter type. These values get the microsecond value: a value outside the
  range of the nanosecond type, an element of a list, a `SizedArray`, or a `Map`
  for a `VARIANT` parameter, and an element of a `VARIANT[]` or a
  `MAP(..., VARIANT)` parameter. In a `Variant` payload, each time leaf, also
  an element of a list payload and a field of an object payload, binds with the
  nanosecond type when it has such digits and fits the range.
- An empty `SizedArray` and an empty `FieldArray` raise the same `SQLError`, of
  the type `ErrorInputInvalid`.
- Add a parameter instance for `FieldValue`, so a row read as `[FieldValue]`
  binds back. A scalar constructor binds as the DuckDB type of the
  constructor, and a `FieldList`, a `FieldArray`, or a `FieldMap` takes the
  element type that its elements give, with the rule of a SQL list literal.
  A `FieldEnum` binds its label as a VARCHAR. An empty `FieldArray` raises
  `SQLError` with the type `ErrorInputInvalid`. A `FieldTimestamp`, a
  `FieldTime`, and a `FieldTimestampTZ` bind with the microsecond type. A value
  with digits below a microsecond binds with the nanosecond type for a
  nanosecond parameter, and for a `VARIANT` parameter when it fits the range of
  that type.
- A `SizedArray`, a list, or a `Map` of STRUCT values, UNION values, generic
  records, lists, or arrays with different element types gets the type that
  DuckDB gives a SQL list literal of the elements, for example
  `STRUCT(a INTEGER, b INTEGER)` for `{'a': 1}` and `{'b': 2}`. Elements with
  no common type raise the `SQLError` of DuckDB. Version 0.3 raised an error
  for each `SizedArray` with different element types.
- A list or a `Map` of such elements that has no element, and a `SizedArray`, a
  list, or a `Map` with only NULL elements, take the element type of the
  parameter when the parameter has a known type, for example for an `INSERT`
  into a typed column. An empty `SizedArray` raises an error, as an entry above
  says. For a parameter with no known type, such a list of generic records
  through `ViaDuckDB` takes the STRUCT or UNION type of the record. Each other
  such list or `Map` with only NULL elements takes the type of the SQL list
  literal, such as `"NULL"[]`, and each other empty list or `Map` takes the
  type NULL, as `[]` and `MAP {}` have. Version 0.3 raised an error for an
  `SizedArray` of NULL elements.
- Some parameters bind for the type that DuckDB gives the parameter: a time
  value with digits below a microsecond, a `SizedArray`, a list, a `Map`, a
  manual STRUCT, TUPLE, or UNION value, and an `Integer` or a `Natural` outside
  the HUGEINT range. `executeMany` reads these types one time for each call. A
  column type that changes during the call does not change how the later rows of
  that call bind.
- An `Integer` or a `Natural` parameter binds as a HUGEINT value when the value
  is in the HUGEINT range. Before, it bound as a BIGNUM value in each case. In
  DuckDB 2.0.0 the casts from BIGNUM to the integer types have three defects. A
  cast to HUGEINT, UHUGEINT, or DECIMAL fails. A cast of a negative value to an
  unsigned type gives a wrapped value. A cast of a value of 2^128 or more gives
  the value modulo 2^128. DuckDB checks the range of a HUGEINT value for its
  target. A value outside the HUGEINT range binds as BIGNUM, or as UHUGEINT for
  a UHUGEINT parameter that can hold it. For each other integer or DECIMAL
  parameter, such a value raises an `SQLError` of the type
  `ErrorTypeConversion`. `typeof(?)` is thus HUGEINT for an `Integer` in the
  HUGEINT range. Bind a `BigNum` to bind a BIGNUM value in each case. A
  `SizedArray` of `Integer` or `Natural` values takes the element type of its
  target when that type is an integer type or DECIMAL, so DuckDB checks the
  range of each element. Before, a negative element for an unsigned array column
  was stored as a wrapped value. For each other target, a `SizedArray`, a list,
  or a `Map` of such values takes the type that its elements give, as a SQL list
  literal of the HUGEINT and BIGNUM values: `[1, 2^64]` is `HUGEINT[]`,
  `[1, 2^200]` is `BIGNUM[]`, and an empty list or a list of only NULL elements
  is `"NULL"[]`. The rule follows the column type name BIGNUM, so an all-NULL
  list of `BigNum` values with no target is also `"NULL"[]` in place of
  `BIGNUM[]`, and a type whose column type name is BIGNUM follows it too.
- `toDuckValue` for an `Integer` or a `Natural` gives a HUGEINT value when the
  value is in the HUGEINT range, and a `Natural` up to 2^128 - 1 gives a
  UHUGEINT value. Each other value raises an `SQLError` of the type
  `ErrorTypeConversion`; use `BigNum` for a larger value. Before, it gave a
  BIGNUM value in each case. DuckDB checks the range when it casts a HUGEINT
  value. Thus `setConfigValue` with -5 for an unsigned option raises an error,
  and a default value from `defaultValue` that its parameter cannot hold raises
  an error at a call that omits the argument. A newtype over `Integer` with the
  default `toField` binds through `toDuckValue`, so its parameter outside the
  HUGEINT range also raises this error.
- An `Integer` declares HUGEINT and a `Natural` declares UHUGEINT as a column of
  a typed row, an argument, and a result, as for a field of a generic record. A
  list or a `Map` of them in a typed row has HUGEINT or UHUGEINT elements. The
  column type name (`duckdbColumnTypeFor`) still gives BIGNUM for them, the type
  of a parameter that holds each value.
- A product type with no fields has one encoding: the STRUCT without fields,
  which DuckDB shows as `{}`. `genericToFieldValue` gives this STRUCT, as the
  `ViaDuckDB` binding and `genericToStructValue` did before. A constructor with
  no fields in a sum type has this STRUCT as its payload. This includes each
  constructor of an enum-like sum type, such as `data Colour = Red | Blue`.
  Version 0.3 gave `FieldNull` in these two places, so `Just x` and `Nothing`
  of such a type were the same value in a field. The decoders accept
  `FieldNull` and the STRUCT without fields.
- A value that is not NULL with the declared type SQLNULL raises a conversion
  error. Before, it was bound as NULL with no error. This applies to a manual
  `StructValue`, `TupleValue`, or `UnionValue`, to a LIST of that type, and to
  a `Variant` that holds such a value.
- `errSQLType` of a `ResultError`, and the `SQLError` message of a failed
  conversion, give the DuckDB type names `TIMESTAMPTZ` and `TIMETZ`. Earlier
  versions gave `TIMESTAMP_TZ` and `TIME_TZ`, which DuckDB does not accept as
  type names.
- `errSQLType` of a `ResultError`, and the `SQLError` message of a failed
  conversion, give the type names of DuckDB's `typeof`: `TINYINT`, `SMALLINT`,
  `INTEGER`, `BIGINT`, and `VARCHAR`. Earlier versions gave `INT1`, `INT2`,
  `INT4`, `INT8`, and `TEXT`. The errors of DuckDB use `INT8` for the 8-bit
  type, not for `BIGINT`.
- `duckdbColumnType` gives `VARCHAR` for `Text` and `String`. Earlier versions
  gave `TEXT`.
- A DECIMAL read as `Double` or `Float`, and a BIGINT read as `Float`, give
  the value of the cast of DuckDB to DOUBLE or FLOAT. Earlier versions rounded
  two times, so the value could differ from the cast in the last bit. For
  example, `2706284552926637.70::DECIMAL(18,2)` read as `2706284552926638.0`,
  and the cast gives `2706284552926637.5`. For scale 0 and a width of 19 to 38,
  the cast of DuckDB does not always give the nearest value, and the library
  gives the value of the cast. As seen in CI, the DuckDB 2.0.0 build for macOS
  on Apple Silicon rounds some BIGINT values above 2^53 two times in its cast
  to FLOAT, and the library gives the nearest value there.
- A BOOLEAN read as `Text` or `String` gives `true` or `false`, as the cast to
  VARCHAR does. Earlier versions gave `1` or `0`.
- A `FromField` instance reads another SQL type only when it gives the value
  of the cast of DuckDB, or an error. The Haddock of each instance gives the
  SQL types that it reads. MIGRATION.md gives the SQL to write in place of each
  read that the next three entries remove.
- A TIMESTAMP, TIMESTAMP_S, TIMESTAMP_MS, TIMESTAMP_NS, or DATE read as
  `UTCTime`, and a TIMESTAMPTZ or TIMESTAMPTZ_NS read as `LocalTime`, raise the
  error of an incompatible column, also in the `Unbounded` forms. The casts of
  DuckDB use the TimeZone setting of the session. Earlier versions used UTC.
- A FLOAT or DOUBLE read as `Text` or `String` raises the error of an
  incompatible column. Earlier versions gave the text of `show`, for example
  `1.0e-2` for 0.01, where the cast gives `0.01`.
- A VARCHAR read as `ByteString` raises the error of an incompatible column.
  Earlier versions gave the UTF-8 bytes, where the cast to BLOB reads escape
  sequences.
- `FieldEnum` holds the index and the label of an ENUM value:
  `FieldEnum Word32 Text`. An ENUM value reads as `Text` or `String` with its
  label, as the cast to VARCHAR gives it. Earlier versions raised an error. An
  ENUM value read as an integer type raises the error of an incompatible
  column. Earlier versions gave the index, where the cast of DuckDB parses the
  label. The reader reads a label through the dictionary of the type and does
  not cast. A result column reads each label that it needs one time for each
  execution. The readers of a MAP key or value, of an argument, and of a COPY
  TO row read the labels again for each vector. A child of a STRUCT, a TUPLE,
  or a UNION reads the whole dictionary one time for each execution.
- A `FieldEnum` inside a value of a declared ENUM type binds its label, not its
  index. A label that is not in the dictionary raises `SQLError` with the type
  `ErrorTypeConversion`, as the cast of DuckDB gives for that label.
- `displayException` of a `ResultError` gives the text of the error, with the
  column and the two types, as the `SQLError` of a column. Earlier versions
  gave the derived `show`. The error of a field of a `ViaDuckDB` record names
  the field, for example
  `duckdb-simple: field stampedAt: a value has type TIMESTAMP but expected UTCTime`.
- A list field of a generic record reads an ARRAY, as a top-level list does.
  Earlier versions read only a LIST in a field.
- The errors of the generic decoders name the SQL type of a value, for
  example
  `duckdb-simple: field xs: a value has type MAP(VARCHAR, BIGINT) but expected LIST or ARRAY`.
  Earlier versions printed the derived `show` of the whole value.
- Two bind errors name the SQL type of the value in the same way:
  `cannot encode a value of type INTEGER as ...` and
  `unsupported scalar conversion for BIGINT from a value of type VARCHAR`.
  Earlier versions printed the derived `show` of the whole `FieldValue`.
- A `Variant` read accepts only a value that a VARIANT can hold. A column that
  holds an ENUM, a MAP, a UNION, an ARRAY, a TUPLE, a STRUCT that is not in the
  form of a VARIANT object (each field of the type VARIANT, the keys in
  ascending order), or a GEOMETRY with a CRS, at any depth, raises the error of
  an incompatible column. Earlier versions wrapped the value, which DuckDB's cast
  to VARIANT changes. A type that is or contains JSON, at any depth, also raises
  that error, because DuckDB casts JSON to VARIANT by parsing the text.
- Preserve the previous set of bindings when positional or named parameter
  validation or conversion fails.
- Allow session variables to supply omitted named parameters. Too few named
  parameters no longer raise `FormatError`. Too many named parameters still
  raise it.
- Reject duplicate named parameters with DuckDB's ASCII case rules. Keep
  distinct non-ASCII names separate. Preserve sparse numeric parameter names
  such as `$3` and distinguish quoted parameter names that start with
  `$`, `:`, or `@`.
- Resolve configuration names and aliases case-insensitively. Use DuckDB's
  ASCII identifier rules for catalog names and top-level schemas.
- `deleteFunction` reports the error from DuckDB. DuckDB does not permit
  deletion of functions registered through the C API, so the call raises
  `SQLError` for a function made with `createFunction`. Version 0.3 ignored
  this error. A `WARNING` pragma on `deleteFunction` causes a compile-time
  warning at each use. A build with `-Werror` must allow that warning, for
  example with `-Wno-error=deprecations`.
- Add the optional `quack-tests` suite for authenticated remote queries,
  parameter binding, writes, streaming, and nanosecond timestamps.

## 0.3.0.0

- Use native DuckDB 1.5.6 by default. Keep native support for DuckDB >= 1.5.3
  and < 1.6. Test native versions 1.5.3 through 1.5.6.
- Require `duckdb-ffi >= 1.5.6.0` for the updated native bindings.
- Decode VARIANT results to the `FieldValue` of the stored value, so existing
  `FromField` instances read them. Objects decode to `FieldStruct` values with
  VARIANT fields, in entry order. The decoder checks DuckDB's private 1.5
  format and payload bounds, and rejects cyclic child references. It has no
  depth limit for acyclic values.
- Add `Variant`, a `FieldValue` that binds as a VARIANT, and `variantObject`,
  which builds an object payload. Scalars keep their native type. Object
  parameters reject duplicate and NUL-containing keys, and objects with only
  an empty key, because the native constructors cannot represent these names.
  `Variant` has no `ToDuckValue` instance, and `logicalTypeFromRep` raises an
  error for VARIANT.
- A VARIANT timestamp payload outside the microsecond range binds as a
  millisecond or second timestamp, so it keeps its value.
- Read the VARIANT type and GEOMETRY types for a list of CRS definitions,
  because the C API cannot create them. A connection reads them with one
  query on a separate connection, the first time a parameter needs one.
  Parameters use these types. Add `ConnectionOptions`, `openWithOptions`, and
  `withConnectionWithOptions` to set the CRS list, which defaults to
  `OGC:CRS84`.
- Array parameters use the element's `ToField` instance. Elements require
  `ToField` and `DuckDBColumnType`. Add a `ToDuckValue` instance for arrays
  whose elements have `ToDuckValue`. It does not need a connection.
- Array parameters of STRUCT values, UNION values, generic records, and
  arrays bind. They take the element type of the first element that is not
  NULL. The other non-NULL elements must have the same type, including field
  names, decimal precision and scale, and nested types. Different types raise
  an error, so DuckDB cannot cast away fields or round values. An empty or
  all-NULL array of these elements raises an error. Scalar elements keep the
  type of their column type name.
- A GEOMETRY payload decodes to `FieldGeometry` with raw WKB. Import those
  bytes with `ST_GeomFromWKB(?)::VARIANT`.
- Add parameter and result instances for `Data.Geometry.Geometry` from
  `geometry-simple`. It provides decoded shapes, unboxed coordinate vectors,
  and runtime coordinate layouts. This type does not store CRS metadata.
  `RawGeometry` retains WKB and CRS without decoding coordinates. Existing
  `ByteString` results still return WKB. Empty points remain distinct from SQL NULL.
- Use `geometry-simple >= 0.1.1.0` for pure geometry types and codecs.
  Structured parameters use its WKT writer and DuckDB's native cast.
  `RawGeometry` has no parameter instance. Import its WKB with
  `ST_GeomFromWKB` and apply its CRS with `ST_SetCRS`. This preserves mixed
  layouts, dimensional empties, and native NaN payloads without WKT conversion.
- Add `FieldGeometry` and `LogicalTypeGeometry` to the public value and type
  representations. Update exhaustive matches when upgrading.
  Nested result decoding retains raw WKB and CRS. Generic parameters with
  non-NULL `FieldGeometry` values raise an error instead of converting their
  bytes through WKT. Construct those nested values with explicit SQL import.
- Keep CRS metadata in this package. The standalone shape has no CRS.
  Both forms own their memory and remain usable after the connection closes.
  CRS text can hold an identifier, a custom name, or a full WKT2/PROJJSON
  definition.
- Composite parameters keep GEOMETRY CRS metadata for the CRS definitions
  that the connection read. Other CRS definitions bind without a CRS, and
  `logicalTypeFromRep` creates `GEOMETRY` with no CRS. Insert the value into a
  column with a CRS, or cast it in SQL, to apply the CRS.
- Read STRUCT and UNION type metadata once for each result vector instead of
  once for each row. Prepare their direct child readers at the same time.
  A local benchmark with a CRS-tagged GEOMETRY field ran about ten times faster.
  LIST, ARRAY, and MAP decoders can still read child metadata for each parent row.
- `Database.DuckDB.Simple.Internal` changes. `StatementStreamChunk` keeps one
  reader for each column in `statementStreamChunkReaders`, and
  `StatementStreamChunkVector` is removed. The module also exports
  `withTypeCache`, `fetchPrepareError`, `duckDBTypeFromName`, and
  `duckDBTypeToName`.

## 0.2.0.0

### Query execution and resource lifetime

- Add `Database.DuckDB.Simple.Deprecated.Streaming` for callers that need native
  streaming. It provides row folds, cursors, and Arrow folds with a deprecation
  warning. Both execution modes share decoding and resource cleanup. Native
  chunk fetching is interruptible, including cleanup of a chunk fetched just
  before cancellation. Default APIs continue to use materialized execution.
- Previously, a long native query could defer Ctrl-C until execution finished.
  Query preparation and execution now run in a worker so the caller can receive
  asynchronous exceptions. Cancellation interrupts DuckDB and waits for the
  worker before releasing its resources. Prompt cancellation requires the
  threaded RTS. Native code and Haskell callbacks must return before cleanup
  can finish.
- Add scoped Arrow batch export through `foldArrow` and `foldArrow_`. The
  callback receives a separate schema and array for each batch. Consumers may
  release or move them under the Arrow C Data Interface. The fold releases
  remaining contents on every exit path. This uses the supported schema/chunk
  conversion API and retains a materialized native result while the fold runs.
- The initial Arrow fold shared one borrowed schema across callbacks. Consumers
  such as `dataframe-arrow-bridge` release that schema when they import a batch,
  which made subsequent batches unusable. Each batch now has its own schema.
  Moved root objects remain usable after query and connection close; their
  consumer must release them.

- Previously, cursors decoded rows with prepare-time column types. Parameter
  binding or schema rebinding could change those types and cause truncated
  values or invalid memory access. Cursors now read types from the executed
  result. This addresses the streaming failures in #18.
- Cursors use the supported materialized execution API. DuckDB 1.5 provides
  native streaming only through deprecated entry points, which the default
  interface does not use. Folds decode one row at a time, but native result
  memory still depends on the result size. Fetch failures now produce SQL
  errors; previously, they were indistinguishable from end of input.
- Previously, reading past EOF could execute the statement again, including
  INSERT statements. Cursors now remain exhausted until an explicit reset.
  Clearing bindings also destroys any active result.
- Previously, exceptions during result decoding could skip native destruction.
  Results, chunks, and nested logical types now have exception-safe cleanup.
  Cursor state records chunk ownership before decoding and clears it before
  destruction, so cancellation cannot cause a leak or a second destruction.
- Previously, GC could finalize a connection or statement during its last
  native call. The binding now keeps the Haskell owner alive until the call
  returns. Reads through a closed parent connection fail before native access.
- Previously, streaming rejected STRUCT and UNION columns even though the
  shared decoder supported them. Eager queries and cursors now use the same
  row decoder, including nested collections and NULLs.
- Previously, a rollback failure could replace the exception from the user's
  transaction. The original exception is now preserved. A failed commit also
  attempts rollback.

### Callbacks and native helpers

- Previously, failed scalar, COPY, or logging registration could free callback
  resources twice. Registration now transfers ownership once and releases
  resources acquired before a failure. Static destructors avoid allocating
  a separate destructor callback for each registration.
- Previously, callback closures or query state could remain live on a long-lived
  connection after replacement or execution. Cleanup now releases scalar
  worker state, COPY state, and replaced closures before connection close.
- Previously, exceptions during callback initialization or error formatting
  could escape into native code. Scalar and COPY callbacks now report SQL
  errors. Logging callbacks contain exceptions because their API has no error
  channel. This includes asynchronous exceptions raised inside a callback.
- Previously, DuckDB could skip a scalar callback when an argument was NULL.
  Callbacks now receive those arguments. Use `Maybe` to accept NULL; a
  non-nullable Haskell argument produces a conversion error.
- Previously, Word and Word64 scalar results used signed BIGINT storage and
  could overflow. They now use UBIGINT. Float callbacks preserve NaN, infinity,
  and negative zero without depending on compiler optimization rules.
- Catalog, configuration, and filesystem helpers now bracket native allocations
  on failure paths. File reads reject sizes that cannot fit a Haskell buffer.
  Unsupported catalog entry kinds fail before the native lookup.

### Value conversion

- Previously, temporal infinity could abort the process or decode as an
  unrelated finite value. `Database.DuckDB.Simple.Time` now provides `Unbounded`,
  `Date`, `LocalTimestamp`, and `UTCTimestamp` to read and bind both infinities.
  Ordinary `Day`, `LocalTime`, and `UTCTime` report a conversion error for
  infinity. Floating-point NaN and infinities remain supported.
- `FieldDate`, `FieldTimestamp`, and `FieldTimestampTZ` now hold `Unbounded`
  payloads. Wrap existing finite payloads in `Finite`. Custom `FromField`
  instances can inspect infinity before conversion. Generic composites and
  nested collections preserve infinity and NULL separately.
- Previously, binding dates outside native storage limits could abort in C++.
  Finite date/time conversions now use checked epoch arithmetic and reject
  out-of-range inputs with Haskell exceptions.
- Previously, TIMESTAMP_S and TIMESTAMP_MS decoding multiplied Int64 values
  into microseconds and could overflow. Each timestamp family now retains its
  own units. Composite TIMESTAMP_S/MS/NS and TIME_NS values can be rebound
  without losing units, nanoseconds, or typed NULLs.
- Previously, UTCTime parameters had SQL type TIMESTAMP and could change their
  meaning under a non-UTC session timezone. They now have type TIMESTAMPTZ.
- Previously, Float parameters used DOUBLE, which hid a missing REAL decoder.
  Float parameters now use FLOAT, and REAL results decode to Float or Double.
  NaN, infinity, and negative zero remain supported. Narrowing a finite Double
  that exceeds Float's range now fails instead of producing infinity.
- Previously, Int8 and unsigned narrowing conversions could wrap out-of-range
  values. They now report conversion errors. Intermediate signed and unsigned
  values remain 64-bit until the target bounds have been checked.
- Previously, text parameters were terminated at an embedded NUL. Text and
  String parameters now pass their UTF-8 byte length and preserve NULs. SQL,
  native names, paths, and configuration strings reject NUL to prevent silent
  truncation. Native names and error messages are decoded as UTF-8.
- DECIMAL values retain their exact integer representation. Invalid width,
  scale, or magnitude now fails before native construction. Invalid ENUM
  indexes, UNION tags, and composite constructors also produce controlled errors.
- Previously, BIT padding could give incorrect SQL bit counts. Padding now
  follows DuckDB's representation; unsupported empty or malformed inputs fail
  before native use.
- Previously, generic records and sums decoded by position. They now match
  field and member names and reject incompatible schemas. NULL non-nullable
  products report a conversion failure instead of reaching a partial `error`.
- Previously, a NULL UNION payload could lose its declared member type. Typed
  NULL payloads now retain that type through native construction.
- TIMETZ offsets containing seconds now fail when decoding to Haskell's
  minute-based TimeZone. Invalid clock components and offsets fail before
  binding instead of being rounded or narrowed silently.

### Testing and compatibility

- Add an optional DataFrame integration suite with `-fdataframe-tests`. It
  imports several Arrow batches through `dataframe-arrow-bridge` and checks
  values, NULLs, column order, consumer failures, and use after connection close.
  CI runs it on Linux and macOS. The ordinary suite also checks consumption,
  ownership transfer, and cleanup after a consumer has released its objects.
- Add crash reproductions for #18, real native ownership tests, and sustained
  checks for long-lived connections, callback release, and cancellation.
  Property tests now include embedded NUL rather than filtering it out.
- Add repeatable benchmarks with checked results. Linux CI checks callback
  and cancellation workloads under Valgrind.
- Raise the minimum native DuckDB version to 1.5.3.
- Use GHC 9.14.1 by default. Test the latest stable patch release in each GHC
  series from 9.6 to 9.14.

## 0.1.5.2
- Fix a connection leak: `close` and the connection finalizer built the close action but then discarded it, so the DuckDB connection and database handles stayed open. Every leaked database instance also kept its own DuckDB thread pool alive. (Reported by @winitzki, see #15.)
- Fix the same defect in `closeStatement`, which discarded the action that destroys the prepared statement. (Fixed by @bgamari in #15.)
- Add a `duckdb-simple-leak-test` test suite that runs many open/close cycles and fails if the thread count or the resident set size of the process grows.

## 0.1.5.1
- Re-export the `RowParser` data constructor from `Database.DuckDB.Simple.FromRow`, restoring the API that `0.1.5.0` unintentionally broke (see #6). Downstream packages such as `beam-duckdb` rely on this constructor. (Sorry!)

## 0.1.5.0
- Raise the supported DuckDB runtime baseline to `1.5.0+` via the `duckdb-ffi-1.5` dependency line.
- Add DuckDB 1.5 high-level wrappers for startup config inspection and connection setup, catalog lookup, file-system handles, copy-function registration, and custom log storage registration.
- Extend scalar-function support with `createFunctionWithState`, allowing thread-local per-worker execution state backed by the new DuckDB 1.5 scalar init API.
- Deduplicate shared helpers (`withClientContext`, `destroyValue`, `destroyLogicalType`, etc.) into `Internal.hs`.
- Update the test suite for DuckDB 1.5 behavior, including `TIME_NS` decoding and new wrapper coverage for copy/logging/config/catalog/file-system helpers.

## 0.1.2.3
- Move DuckDBColumnType requirement for ToField to DuckValue

## 0.1.2.2
- Add support for reading and writing arrays.
- Added `Database.DuckDB.Simple.Generic` with GHC generics helpers (`GToField`/`GFromField`) for encoding records as DuckDB STRUCTs and sum types as UNIONs, plus a `ViaDuckDB` newtype for convenient @DerivingVia@ support.
- Added `DuckValue` instances for `[]`, `Array Int a`, and `Map k v` to enable lists, arrays, and maps as fields within generically-encoded structs and unions.
- Documented struct/union generic support; added richer tests covering database round-trips and deriving-via examples.
- Support decoding and binding STRUCT and UNION values via new `StructValue`/`UnionValue` helpers and corresponding `FromField`/`ToField` instances.

## 0.1.2.0
- Added LIST/MAP coverage note: LIST columns decode into Haskell lists and MAP columns into strict `Map k v`, with matching parameter bindings via `ToField`.
- Taught `FromField` to interpret `FieldBigNum` as `Integer`/`Natural` and added matching `ToField` instances for `BigNum`, `Integer`, and `Natural` so BIGNUM parameters round-trip without truncation.
- Added `duckdbColumnType` helper and `DuckDBColumnType` class, exposing the DuckDB column type associated with each `ToField` instance.
- Fixed UUID decoding by undoing DuckDB’s upper-word bias and added a UUID round-trip regression test.
- Fixed BIT encoding and decoding

## 0.1.1.2
- Broadened `FieldValue` and `FromField` coverage to handle all DuckDB scalar types, including intervals, HUGEINT/UHUGEINT, decimals (with metadata), time/timestamp with additional precisions, timezone-aware values, bit strings, bignums, and enums.
- Fixed enum decoding for both query results and scalar-function inputs by honouring the logical type’s underlying storage width (uint8/uint16/uint32).
- Ensured decimal vectors read accurate width/scale metadata when materializing results or invoking UDFs.
- Added unsigned `ToField` bindings that route through DuckDB’s native uint creators and exposed `FromField Word`.
- Expanded the test suite with regressions covering unsigned round-trips, huge integers, intervals, decimals, and timezone-aware values.

## 0.1.0.0
- Initial release
