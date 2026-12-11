{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      : Database.DuckDB.Simple.V2.Registration
-- Description : Advanced V2 registration with Haskell callbacks.
--
-- The library allocates the callback pointers. It gives their cleanup to DuckDB in the user data of the
-- native object. DuckDB runs the cleanup when it releases the object. See Note [Callback ownership] in
-- <src/Database.DuckDB.Simple.Callback.html Database.DuckDB.Simple.Callback>.
-- Callback info and context handles are borrowed and must
-- not escape the callback. Use @Database.DuckDB.FFI.V2@ operations with 'checked'
-- and 'output' in callbacks.
--
-- The registration user-data slot is reserved for callback cleanup. Use Haskell
-- closures for registration data and 'setCallbackState' for bind or execution
-- state. A state getter with a different type than its setter raises an error.
-- Synchronize access to state that DuckDB shares between workers.
--
-- The pinned V2 API has no custom file-system registration API. Use
-- @Database.DuckDB.Simple.Logging@ for managed log-sink registration.
--
-- Use this module when the typed functions of "Database.DuckDB.Simple.Function" cannot express a
-- registration. This module adds named-only and variadic parameters, parameter defaults, a return type that
-- a callback resolves, function properties, function documentation, and callbacks that read and write
-- native vectors. A registration has three parts: the parameters from 'parameter', a record of callbacks
-- from 'scalarCallbacks', 'aggregateCallbacks', or 'tableCallbacks', and a call of
-- 'registerScalarFunction', 'registerAggregateFunction', or 'registerTableFunction'. The functions with the
-- suffix @With@ give the native builder to a configuration action and accept an extension target.
--
-- The examples of the V2 modules use the extensions @BlockArguments@ and @OverloadedStrings@, and these
-- imports:
--
-- > import Control.Exception (bracket)
-- > import Control.Monad (forM, forM_)
-- > import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
-- > import Data.Int (Int64)
-- > import qualified Data.Text as Text
-- > import Database.DuckDB.FFI.V2
-- > import Database.DuckDB.Simple hiding (bind, execute)
-- > import qualified Database.DuckDB.Simple.Logging as Logging
-- > import Database.DuckDB.Simple.LogicalRep (LogicalTypeRep (..))
-- > import qualified Database.DuckDB.Simple.V2.Copy as V2Copy
-- > import qualified Database.DuckDB.Simple.V2.FunctionDocs as Docs
-- > import qualified Database.DuckDB.Simple.V2.Logging as V2Logging
-- > import Database.DuckDB.Simple.V2.LogicalRep (destroyLogicalType, logicalTypeFromRep, logicalTypeToRep)
-- > import qualified Database.DuckDB.Simple.V2.Pragma as Pragma
-- > import qualified Database.DuckDB.Simple.V2.Registration as R
-- > import Foreign.C.ConstPtr (ConstPtr (..))
-- > import Foreign.Ptr (castPtr)
-- > import Foreign.Storable (peek, peekElemOff, poke, pokeElemOff, sizeOf)
--
-- The examples also use these definitions. The helpers read and write the rows of a BIGINT vector. Each
-- helper flattens the vector before it reads or writes the data. Then each row has its own slot in the data.
--
-- > bigint :: R.TypeDeclaration
-- > bigint = R.StructuredType (LogicalTypeScalar LogicalTypeIdBigInt)
-- >
-- > readIntegers :: Int -> DuckDBV2VectorHandle -> IO [Int64]
-- > readIntegers count vector = do
-- >   R.checked (c_duckdb_v2_vector_flatten vector)
-- >   raw <- R.output (c_duckdb_v2_vector_get_data_mutable vector)
-- >   mapM (peekElemOff (castPtr raw)) [0 .. count - 1]
-- >
-- > writeIntegers :: DuckDBV2VectorHandle -> [Int64] -> IO ()
-- > writeIntegers vector values = do
-- >   R.checked (c_duckdb_v2_vector_set_size vector (fromIntegral (length values)))
-- >   R.checked (c_duckdb_v2_vector_flatten vector)
-- >   raw <- R.output (c_duckdb_v2_vector_get_data_mutable vector)
-- >   forM_ (zip [0 ..] values) \(index, value) -> pokeElemOff (castPtr raw) index value
module Database.DuckDB.Simple.V2.Registration (
  RegistrationTarget (..),
  withRegistrationFactory,
  TypeDeclaration (..),
  DefaultValue (..),
  defaultValue,
  FunctionParameter (..),
  parameter,
  FunctionSignature (..),
  FunctionProperties,
  ContextCallback,
  BindCallback,
  ScalarCallbacks (..),
  scalarCallbacks,
  AggregateCallbacks (..),
  aggregateCallbacks,
  TableCallbacks (..),
  tableCallbacks,
  OperatorCallbacks (..),
  operatorCallbacks,
  registerScalarFunction,
  registerScalarFunctionWith,
  registerScalarFunctionWithStats,
  registerAggregateFunction,
  registerAggregateFunctionWith,
  registerAggregateFunctionWithStats,
  registerAggregateFunctionWithCleanup,
  registerTableFunction,
  registerTableFunctionWith,
  registerTableFunctionWithStats,
  registerTableInOutFunction,
  registerTableInOutFunctionWith,
  registerCast,
  registerCastWith,
  registerCustomType,
  registerCustomTypeOn,
  registerCustomTypeWith,
  registerMacroFunctionWith,
  registerReplacementScan,
  registerReplacementScanOn,
  registerInstanceReplacementScan,
  setCallbackState,
  getCallbackState,
  withTypeDeclaration,
  configureFunctionSignature,
  checked,
  output,
  destroy,
  nullHandle,
  withText,
  readText,
  outputText,
) where

import Control.Exception (bracket, throwIO)
import Control.Monad (forM_, when)
import Data.Dynamic (dynTypeRep, fromDynamic, toDyn)
import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Typeable (Typeable, typeRep)
import Data.Void (Void)
import Database.DuckDB.Simple.Callback (
  RegistrationTarget (..),
  attachOpaque,
  checkQueryThreads,
  checkTargetThreads,
  guardContext,
  install,
  installAll,
  installOptional,
  readCallbackState,
  runCallback,
  runCallbackWith,
  transferCallbackState,
  withCallbackResources,
  withCallbackResourcesFinally,
  withDataSource,
  withOperator,
  withRegistrationFactory,
  withTarget,
 )
import Database.DuckDB.Simple.Internal (Connection, Instance, withConnectionHandle, withInstanceHandle)
import Database.DuckDB.Simple.LogicalRep (TypeDeclaration (..))
import Database.DuckDB.Simple.Native
import Database.DuckDB.Simple.ToField (ToDuckValue (..))
import Database.DuckDB.Simple.V2.LogicalRep (logicalTypeFromRep)
import Foreign.Ptr (Ptr)

-- | Construct an owned native default value through the borrowed factory of
-- the registration target. Registration releases the value.
--
-- > R.DefaultValue (\factory -> R.output (c_duckdb_v2_value_create_bigint factory 35))
newtype DefaultValue = DefaultValue (DuckDBV2FactoryHandle -> IO DuckDBV2ValueHandle)

-- | Use a typed Haskell value as a default. It works on a connection target and
-- on an extension target.
defaultValue :: (ToDuckValue a) => a -> DefaultValue
defaultValue value = DefaultValue (\factory -> toDuckValue factory value)

-- | One parameter. Native V2 validates parameter order, names, and defaults.
data FunctionParameter = FunctionParameter
  { parameterName :: Text
  -- ^ The parameter name.
  , parameterType :: TypeDeclaration
  -- ^ The declared parameter type.
  , parameterDefault :: Maybe DefaultValue
  -- ^ The optional default value.
  , parameterKind :: DuckDBV2FunctionParameterKind
  }

-- | Declare a required parameter accepted by position or by name.
-- Change a field to add a default or to use another parameter kind:
--
-- > (R.parameter "count" bigint){R.parameterDefault = Just (R.defaultValue (3 :: Int64))}
-- > (R.parameter "right" bigint){R.parameterKind = DuckDBV2FunctionParameterKindNamedOnly}
parameter :: Text -> TypeDeclaration -> FunctionParameter
parameter name dtype = FunctionParameter name dtype Nothing DuckDBV2FunctionParameterKindStandard

-- | Function parameters and an optional return type. Table functions use Nothing.
data FunctionSignature = FunctionSignature
  { signatureParameters :: [FunctionParameter]
  , signatureReturnType :: Maybe TypeDeclaration
  }

-- | Native function properties. Scalar and aggregate functions default to fallible.
type FunctionProperties = [(DuckDBV2FunctionPropertyKey, DuckDBV2FunctionPropertyValue)]

-- | A callback with a borrowed execution context. Exceptions become SQL errors.
type ContextCallback info = info -> DuckDBV2ContextHandle -> IO ()

-- | A bind callback with borrowed input metadata, output metadata, and context.
type BindCallback result = DuckDBV2FunctionBindInfoHandle -> result -> DuckDBV2ContextHandle -> IO ()

-- | All scalar function callbacks. The exec callback is required.
data ScalarCallbacks = ScalarCallbacks
  { scalarResolveTypesCallback :: Maybe (BindCallback DuckDBV2ScalarFunctionResolveTypesInfoHandle)
  , scalarBindCallback :: Maybe (BindCallback DuckDBV2ScalarFunctionBindInfoHandle)
  , scalarInitCallback :: Maybe (ContextCallback DuckDBV2ScalarFunctionInitInfoHandle)
  , scalarExecCallback :: ContextCallback DuckDBV2ScalarFunctionExecInfoHandle
  }

-- | Use one exec callback and no optional scalar callbacks.
scalarCallbacks :: ContextCallback DuckDBV2ScalarFunctionExecInfoHandle -> ScalarCallbacks
scalarCallbacks execute = ScalarCallbacks Nothing Nothing Nothing execute

-- | All aggregate callbacks. Bind and state destruction are optional.
-- Aggregate state callbacks have no context in native V2. Native cleanup ignores
-- destroy-callback errors after exception containment.
data AggregateCallbacks = AggregateCallbacks
  { aggregateBindCallback :: Maybe (BindCallback DuckDBV2AggregateFunctionBindInfoHandle)
  , aggregateSizeCallback :: DuckDBV2AggregateFunctionSizeInfoHandle -> IO ()
  , aggregateInitCallback :: DuckDBV2AggregateFunctionInitInfoHandle -> IO ()
  , aggregateUpdateCallback :: DuckDBV2AggregateFunctionUpdateInfoHandle -> IO ()
  , aggregateCombineCallback :: DuckDBV2AggregateFunctionCombineInfoHandle -> IO ()
  , aggregateFinalizeCallback :: DuckDBV2AggregateFunctionFinalizeInfoHandle -> IO ()
  , aggregateDestroyCallback :: Maybe (DuckDBV2AggregateFunctionDestroyInfoHandle -> IO ())
  }

-- | Use the required aggregate callbacks and no optional callbacks.
aggregateCallbacks
  :: (DuckDBV2AggregateFunctionSizeInfoHandle -> IO ())
  -> (DuckDBV2AggregateFunctionInitInfoHandle -> IO ())
  -> (DuckDBV2AggregateFunctionUpdateInfoHandle -> IO ())
  -> (DuckDBV2AggregateFunctionCombineInfoHandle -> IO ())
  -> (DuckDBV2AggregateFunctionFinalizeInfoHandle -> IO ())
  -> AggregateCallbacks
aggregateCallbacks size initialize update combine finalize =
  AggregateCallbacks Nothing size initialize update combine finalize Nothing

-- | All table callbacks and the projection-pushdown setting.
-- The claim-batch callback is part of the pinned unstable V2 API.
--
-- A filter pushdown callback must not accept a BETWEEN node. For
-- @c BETWEEN 201 AND 203@, DuckDB 2.1 calls the callback two times: first with
-- an AND of @c >= 201@ and @c <= 203@, then with the BETWEEN node. The C API
-- has no call that reads whether a bound of a BETWEEN node is inclusive
-- (<https://github.com/duckdb/duckdb/issues/25391 DuckDB issue 25391>). DuckDB
-- removes an accepted predicate from the query, so the scan returns wrong rows.
data TableCallbacks = TableCallbacks
  { tableBindCallback :: BindCallback DuckDBV2TableFunctionBindInfoHandle
  , tableInitGlobalCallback :: Maybe (ContextCallback DuckDBV2DataSourceInitGlobalInfoHandle)
  , tableInitLocalCallback :: Maybe (ContextCallback DuckDBV2DataSourceInitLocalInfoHandle)
  , tableExecCallback :: ContextCallback DuckDBV2DataSourceExecInfoHandle
  , tableProgressCallback :: Maybe (ContextCallback DuckDBV2DataSourceProgressInfoHandle)
  , tableFilterPushdownCallback :: Maybe (ContextCallback DuckDBV2TableFunctionFilterPushdownInfoHandle)
  , tablePartitionDataCallback :: Maybe (ContextCallback DuckDBV2DataSourcePartitionDataInfoHandle)
  , tablePartitioningCallback :: Maybe (ContextCallback DuckDBV2TableFunctionPartitioningInfoHandle)
  , tableClaimBatchCallback :: Maybe (ContextCallback DuckDBV2DataSourceClaimBatchInfoHandle)
  , tableGetBindInfoCallback :: Maybe (ContextCallback DuckDBV2TableFunctionGetBindInfoInfoHandle)
  , tableToStringCallback :: Maybe (DuckDBV2TableFunctionToStringInfoHandle -> IO ())
  -- ^ Report the key-value pairs that a query plan shows for the scan, for
  -- example in EXPLAIN. DuckDB can call it concurrently with the same bind data.
  , tableMetricsCallback :: Maybe (ContextCallback DuckDBV2DataSourceMetricsInfoHandle)
  -- ^ Report the operator metrics of the scan when DuckDB collects them, for
  -- example with profiling.
  , tableProjectionPushdown :: Bool
  }

-- | Use bind and exec callbacks. Disable optional callbacks and projection pushdown.
tableCallbacks :: BindCallback DuckDBV2TableFunctionBindInfoHandle -> ContextCallback DuckDBV2DataSourceExecInfoHandle -> TableCallbacks
tableCallbacks bind execute = TableCallbacks bind Nothing Nothing execute Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing False

-- | The callbacks of a table in-out function. An operator gives the rows of the
-- function from an input, chunk by chunk. 'operatorInput' tells what the input
-- is: the positional arguments of each call, or the rows of a table argument,
-- as in @f((SELECT * FROM t))@. The bind callback declares the result columns,
-- and it can read the input columns with
-- @c_duckdb_v2_table_function_bind_get_input_column_count@ and the functions
-- next to it. The execute callback writes the rows for one input chunk into the
-- output chunk. It reports with @c_duckdb_v2_operator_execute_set_result@ when
-- the output chunk is full before the input chunk is done. The finalize
-- callback writes the rows that the operator held back. DuckDB rejects a
-- finalize callback for an input of arguments.
data OperatorCallbacks = OperatorCallbacks
  { operatorInput :: DuckDBV2TableOperatorInput
  , operatorBindCallback :: BindCallback DuckDBV2TableFunctionBindInfoHandle
  , operatorInitGlobalCallback :: Maybe (ContextCallback DuckDBV2OperatorInitGlobalInfoHandle)
  , operatorInitLocalCallback :: Maybe (ContextCallback DuckDBV2OperatorInitLocalInfoHandle)
  , operatorExecuteCallback :: ContextCallback DuckDBV2OperatorExecuteInfoHandle
  , operatorFinalizeCallback :: Maybe (ContextCallback DuckDBV2OperatorFinalizeInfoHandle)
  }

-- | Use an input, a bind callback, and an execute callback. Set no optional callback.
operatorCallbacks
  :: DuckDBV2TableOperatorInput
  -> BindCallback DuckDBV2TableFunctionBindInfoHandle
  -> ContextCallback DuckDBV2OperatorExecuteInfoHandle
  -> OperatorCallbacks
operatorCallbacks input bind execute = OperatorCallbacks input bind Nothing Nothing execute Nothing

-- | Register an advanced scalar function on the connection's database.
-- Set an ANY return type only when the resolve-types callback supplies a concrete type.
--
-- The example registers a function with two BIGINT parameters. Each parameter has a default, and the second
-- parameter is named-only. The exec callback adds the two arguments of each row.
--
-- > scalarSum :: R.ContextCallback DuckDBV2ScalarFunctionExecInfoHandle
-- > scalarSum info _ = do
-- >   count <- R.output (c_duckdb_v2_scalar_function_exec_get_row_count info)
-- >   columns <- forM [0, 1 :: Int] \index ->
-- >     R.output (c_duckdb_v2_scalar_function_exec_get_arg info (fromIntegral index)) >>= readIntegers (fromIntegral count)
-- >   vector <- R.output (c_duckdb_v2_scalar_function_exec_get_result info)
-- >   writeIntegers vector [sum [column !! row | column <- columns] | row <- [0 .. fromIntegral count - 1]]
-- >
-- > withConnection ":memory:" \connection -> do
-- >   let left = (R.parameter "left" bigint){R.parameterDefault = Just (R.defaultValue (7 :: Int64))}
-- >       right =
-- >         (R.parameter "right" bigint)
-- >           { R.parameterDefault = Just (R.defaultValue (35 :: Int64))
-- >           , R.parameterKind = DuckDBV2FunctionParameterKindNamedOnly
-- >           }
-- >   R.registerScalarFunction
-- >     connection
-- >     "managed_default"
-- >     (R.FunctionSignature [left, right] (Just bigint))
-- >     []
-- >     (R.scalarCallbacks scalarSum)
-- >   rows <- query_ connection "SELECT managed_default(), managed_default(right := 5, left := 3)"
-- >   print (rows :: [(Int64, Int64)]) -- [(42,8)]
registerScalarFunction :: Connection -> Text -> FunctionSignature -> FunctionProperties -> ScalarCallbacks -> IO ()
registerScalarFunction connection name signature properties callbacks = do
  validateName name
  withConnectionHandle connection \native -> withConnectionFactory native \factory ->
    registerScalarFunctionWith
      (ConnectionTarget connection)
      ( \function -> do
          withText name \text textLength -> checked (c_duckdb_v2_scalar_function_set_name function text textLength)
          output (c_duckdb_v2_scalar_function_get_signature function) >>= configureFunctionSignature factory signature
          forM_ properties $ \(key, value) -> checked (c_duckdb_v2_scalar_function_set_property function key value)
      )
      callbacks

{- Note [Managed statistics callbacks]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Statistics callbacks run during query optimization. The registration owns each
callback pointer until DuckDB releases its last native owner. The callback info,
context, and statistics handles are borrowed. Use them only during the callback.
An exception in a callback becomes a SQL error. See Note [Callback ownership] in
Database.DuckDB.Simple.Callback.

Argument statistics are read-only. Result statistics start with both NULL and
non-NULL values possible. Set a possibility to false only if every result meets
that guarantee. An incorrect guarantee can cause wrong query results. Leave
unknown statistics unchanged. Aggregate statistics must also describe the result
of an ungrouped aggregate with no input rows. The table callback receives
the index of the column in the declared schema.
-}

-- | Configure and register a managed scalar function on a connection or extension.
-- The configuration action borrows the builder. Do not set callbacks or user data.
--
-- The example sets the name, the signature, and the description of the function. It uses @scalarSum@ from
-- the example of 'registerScalarFunction'. 'withRegistrationFactory' gives the factory for the types of the
-- signature.
--
-- > withConnection ":memory:" \connection -> do
-- >   let target = R.ConnectionTarget connection
-- >   R.withRegistrationFactory target \factory ->
-- >     R.registerScalarFunctionWith
-- >       target
-- >       ( \function -> do
-- >           R.withText "managed_target_default" (\text textLength -> R.checked (c_duckdb_v2_scalar_function_set_name function text textLength))
-- >           signature <- R.output (c_duckdb_v2_scalar_function_get_signature function)
-- >           R.configureFunctionSignature
-- >             factory
-- >             (R.FunctionSignature [R.parameter "left" bigint, R.parameter "right" bigint] (Just bigint))
-- >             signature
-- >           docs <- R.output (c_duckdb_v2_scalar_function_get_docs function)
-- >           Docs.setFunctionDocs docs Docs.defaultFunctionDocs{Docs.functionDescription = Just "Add two BIGINT values."}
-- >       )
-- >       (R.scalarCallbacks scalarSum)
-- >   rows <- query_ connection "SELECT description FROM duckdb_functions() WHERE function_name = 'managed_target_default'"
-- >   print (map fromOnly rows :: [Text.Text]) -- ["Add two BIGINT values."]
registerScalarFunctionWith :: RegistrationTarget -> (DuckDBV2ScalarFunctionHandle -> IO ()) -> ScalarCallbacks -> IO ()
registerScalarFunctionWith target configure = registerScalarFunctionWithOptionalStats target configure Nothing

-- | Configure and register a managed scalar function with statistics.
-- The arguments are the target, configuration action, statistics callback, and
-- execution callbacks. The configuration action must not set callbacks or user data.
-- See Note [Managed statistics callbacks].
--
-- For a scalar function that always returns a non-NULL value, use this callback
-- as the third argument. Leave the statistics unchanged if NULL is possible.
--
-- > nonNullStats info _ = do
-- >   result <- R.output (c_duckdb_v2_scalar_function_stats_get_result_stats info)
-- >   R.checked (c_duckdb_v2_stats_set_can_have_null result 0)
-- >
-- > R.registerScalarFunctionWithStats target configure nonNullStats callbacks
registerScalarFunctionWithStats
  :: RegistrationTarget
  -> (DuckDBV2ScalarFunctionHandle -> IO ())
  -> ContextCallback DuckDBV2ScalarFunctionStatsInfoHandle
  -> ScalarCallbacks
  -> IO ()
registerScalarFunctionWithStats target configure stats = registerScalarFunctionWithOptionalStats target configure (Just stats)

-- | Register with an optional statistics callback in the same resource owner.
registerScalarFunctionWithOptionalStats
  :: RegistrationTarget
  -> (DuckDBV2ScalarFunctionHandle -> IO ())
  -> Maybe (ContextCallback DuckDBV2ScalarFunctionStatsInfoHandle)
  -> ScalarCallbacks
  -> IO ()
registerScalarFunctionWithOptionalStats target configure stats callbacks =
  withTarget
    target
    c_duckdb_v2_scalar_function_create
    c_duckdb_v2_scalar_function_destroy
    c_duckdb_v2_connection_register_scalar_function
    c_duckdb_v2_extension_register_scalar_function
    \function register ->
      withCallbackResources
        (checkTargetThreads target)
        ( \allocate ->
            installAll
              [ installOptional (scalarResolveTypesCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2ScalarFunctionResolveTypesCallbackFn
                    (DuckDBV2ScalarFunctionResolveTypesCallbackFn_Aux (guardBind callback))
                    (c_duckdb_v2_scalar_function_set_resolve_types_callback function)
              , installOptional (scalarBindCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2ScalarFunctionBindCallbackFn
                    (DuckDBV2ScalarFunctionBindCallbackFn_Aux (guardBind callback))
                    (c_duckdb_v2_scalar_function_set_bind_callback function)
              , installOptional (scalarInitCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2ScalarFunctionInitCallbackFn
                    (DuckDBV2ScalarFunctionInitCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_scalar_function_set_init_callback function)
              , install
                  allocate
                  DuckDBV2ScalarFunctionExecCallbackFn
                  (DuckDBV2ScalarFunctionExecCallbackFn_Aux (guardContext (scalarExecCallback callbacks)))
                  (c_duckdb_v2_scalar_function_set_exec_callback function)
              , installOptional stats $ \callback ->
                  install
                    allocate
                    DuckDBV2ScalarFunctionStatsCallbackFn
                    (DuckDBV2ScalarFunctionStatsCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_scalar_function_set_stats_callback function)
              ]
        )
        (attachOpaque (c_duckdb_v2_scalar_function_set_user_data function))
        \installCallbacks -> do
          checked (c_duckdb_v2_scalar_function_set_property function DuckDBV2FunctionPropertyFallibility DuckDBV2FunctionPropertyFallibilityFallible)
          configure function
          installCallbacks
          register

-- | Register an aggregate function on the connection's database.
-- State memory and its size follow the native V2 aggregate contract.
--
-- The example registers a sum of BIGINT values. The state of a group is one 'Int64' in native memory. The
-- size callback gives the size of the state. The other callbacks read and write the state with @peek@ and
-- @poke@. The finalize callback writes each total at the result offset of the result vector.
--
-- > sumCallbacks :: R.AggregateCallbacks
-- > sumCallbacks = R.aggregateCallbacks stateSize initialize update combine finalize
-- >   where
-- >     stateSize info = R.checked (c_duckdb_v2_aggregate_function_size_set_state_size info (fromIntegral (sizeOf (0 :: Int64))))
-- >     initialize info = do
-- >       count <- R.output (c_duckdb_v2_aggregate_function_init_get_state_count info)
-- >       states <- R.output (c_duckdb_v2_aggregate_function_init_get_states info)
-- >       forM_ [0 .. fromIntegral count - 1] \index -> peekElemOff states index >>= \state -> poke (castPtr state) (0 :: Int64)
-- >     update info = do
-- >       count <- R.output (c_duckdb_v2_aggregate_function_update_get_row_count info)
-- >       states <- R.output (c_duckdb_v2_aggregate_function_update_get_states info)
-- >       values <- R.output (c_duckdb_v2_aggregate_function_update_get_arg info 0) >>= readIntegers (fromIntegral count)
-- >       forM_ (zip [0 ..] values) \(index, value) -> do
-- >         state <- castPtr <$> peekElemOff states index
-- >         total <- peek state
-- >         poke state (total + value :: Int64)
-- >     combine info = do
-- >       count <- R.output (c_duckdb_v2_aggregate_function_combine_get_state_count info)
-- >       sources <- R.output (c_duckdb_v2_aggregate_function_combine_get_sources info)
-- >       targets <- R.output (c_duckdb_v2_aggregate_function_combine_get_targets info)
-- >       forM_ [0 .. fromIntegral count - 1] \index -> do
-- >         source <- peekElemOff sources index >>= peek . castPtr
-- >         target <- castPtr <$> peekElemOff targets index
-- >         total <- peek target
-- >         poke target (total + source :: Int64)
-- >     finalize info = do
-- >       count <- R.output (c_duckdb_v2_aggregate_function_finalize_get_state_count info)
-- >       states <- R.output (c_duckdb_v2_aggregate_function_finalize_get_states info)
-- >       offset <- R.output (c_duckdb_v2_aggregate_function_finalize_get_result_offset info)
-- >       result <- R.output (c_duckdb_v2_aggregate_function_finalize_get_result info)
-- >       raw <- R.output (c_duckdb_v2_vector_get_data_mutable result)
-- >       forM_ [0 .. fromIntegral count - 1] \index -> do
-- >         total <- peekElemOff states index >>= peek . castPtr
-- >         pokeElemOff (castPtr raw) (fromIntegral offset + index) (total :: Int64)
-- >
-- > withConnection ":memory:" \connection -> do
-- >   R.registerAggregateFunction connection "managed_sum" (R.FunctionSignature [R.parameter "value" bigint] (Just bigint)) [] sumCallbacks
-- >   rows <- query_ connection "SELECT managed_sum(i::BIGINT) FROM range(12) t(i) GROUP BY i % 3 ORDER BY i % 3"
-- >   print (map fromOnly rows :: [Int64]) -- [18,22,26]
registerAggregateFunction :: Connection -> Text -> FunctionSignature -> FunctionProperties -> AggregateCallbacks -> IO ()
registerAggregateFunction connection name signature properties callbacks = do
  validateName name
  withConnectionHandle connection \native -> withConnectionFactory native \factory ->
    registerAggregateFunctionWith
      (ConnectionTarget connection)
      ( \function -> do
          withText name \text textLength -> checked (c_duckdb_v2_aggregate_function_set_name function text textLength)
          output (c_duckdb_v2_aggregate_function_get_signature function) >>= configureFunctionSignature factory signature
          forM_ properties $ \(key, value) -> checked (c_duckdb_v2_aggregate_function_set_property function key value)
      )
      callbacks

-- | Configure and register a managed aggregate function on a connection or extension.
-- The configuration action borrows the builder. Do not set callbacks or user data.
registerAggregateFunctionWith :: RegistrationTarget -> (DuckDBV2AggregateFunctionHandle -> IO ()) -> AggregateCallbacks -> IO ()
registerAggregateFunctionWith target = registerAggregateFunctionWithCleanup target (pure ())

-- | Register an aggregate with cleanup owned by its native callback resources.
-- Acquire resources for this cleanup only from the callbacks. Native builder
-- acquisition can fail before setup of callback resources starts. Cleanup runs
-- if that setup fails. After attachment, it runs when the last native
-- callback owner is released, including after a failed configuration or
-- registration. Cleanup exceptions are contained. Cleanup must not use a
-- borrowed registration context. The configuration action must not set callbacks
-- or user data.
registerAggregateFunctionWithCleanup
  :: RegistrationTarget -> IO () -> (DuckDBV2AggregateFunctionHandle -> IO ()) -> AggregateCallbacks -> IO ()
registerAggregateFunctionWithCleanup target cleanup configure =
  registerAggregateFunctionWithOptionalStats target cleanup configure Nothing

-- | Configure and register a managed aggregate function with statistics.
-- The arguments are the target, configuration action, statistics callback, and
-- execution callbacks. The configuration action must not set callbacks or user data.
-- Statistics must include the result of an ungrouped aggregate with no input rows.
-- See Note [Managed statistics callbacks].
registerAggregateFunctionWithStats
  :: RegistrationTarget
  -> (DuckDBV2AggregateFunctionHandle -> IO ())
  -> ContextCallback DuckDBV2AggregateFunctionStatsInfoHandle
  -> AggregateCallbacks
  -> IO ()
registerAggregateFunctionWithStats target configure stats =
  registerAggregateFunctionWithOptionalStats target (pure ()) configure (Just stats)

-- | Register aggregate callbacks and cleanup in the same resource owner.
registerAggregateFunctionWithOptionalStats
  :: RegistrationTarget
  -> IO ()
  -> (DuckDBV2AggregateFunctionHandle -> IO ())
  -> Maybe (ContextCallback DuckDBV2AggregateFunctionStatsInfoHandle)
  -> AggregateCallbacks
  -> IO ()
registerAggregateFunctionWithOptionalStats target cleanup configure stats callbacks =
  withTarget
    target
    c_duckdb_v2_aggregate_function_create
    c_duckdb_v2_aggregate_function_destroy
    c_duckdb_v2_connection_register_aggregate_function
    c_duckdb_v2_extension_register_aggregate_function
    \function register ->
      withCallbackResourcesFinally
        (checkTargetThreads target)
        cleanup
        ( \allocate ->
            installAll
              [ installOptional (aggregateBindCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2AggregateFunctionBindCallbackFn
                    (DuckDBV2AggregateFunctionBindCallbackFn_Aux (guardBind callback))
                    (c_duckdb_v2_aggregate_function_set_bind_callback function)
              , install
                  allocate
                  DuckDBV2AggregateFunctionSizeCallbackFn
                  (DuckDBV2AggregateFunctionSizeCallbackFn_Aux (guardCallback (aggregateSizeCallback callbacks)))
                  (c_duckdb_v2_aggregate_function_set_size_callback function)
              , install
                  allocate
                  DuckDBV2AggregateFunctionInitCallbackFn
                  (DuckDBV2AggregateFunctionInitCallbackFn_Aux (guardCallback (aggregateInitCallback callbacks)))
                  (c_duckdb_v2_aggregate_function_set_init_callback function)
              , install
                  allocate
                  DuckDBV2AggregateFunctionUpdateCallbackFn
                  (DuckDBV2AggregateFunctionUpdateCallbackFn_Aux (guardCallback (aggregateUpdateCallback callbacks)))
                  (c_duckdb_v2_aggregate_function_set_update_callback function)
              , install
                  allocate
                  DuckDBV2AggregateFunctionCombineCallbackFn
                  (DuckDBV2AggregateFunctionCombineCallbackFn_Aux (guardCallback (aggregateCombineCallback callbacks)))
                  (c_duckdb_v2_aggregate_function_set_combine_callback function)
              , install
                  allocate
                  DuckDBV2AggregateFunctionFinalizeCallbackFn
                  (DuckDBV2AggregateFunctionFinalizeCallbackFn_Aux (guardCallback (aggregateFinalizeCallback callbacks)))
                  (c_duckdb_v2_aggregate_function_set_finalize_callback function)
              , installOptional (aggregateDestroyCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2AggregateFunctionDestroyCallbackFn
                    (DuckDBV2AggregateFunctionDestroyCallbackFn_Aux (guardCallback callback))
                    (c_duckdb_v2_aggregate_function_set_destroy_callback function)
              , installOptional stats $ \callback ->
                  install
                    allocate
                    DuckDBV2AggregateFunctionStatsCallbackFn
                    (DuckDBV2AggregateFunctionStatsCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_aggregate_function_set_stats_callback function)
              ]
        )
        (attachOpaque (c_duckdb_v2_aggregate_function_set_user_data function))
        \installCallbacks -> do
          checked
            (c_duckdb_v2_aggregate_function_set_property function DuckDBV2FunctionPropertyFallibility DuckDBV2FunctionPropertyFallibilityFallible)
          configure function
          installCallbacks
          register

-- | Register a table function. Its bind callback declares the result columns.
--
-- The example registers a table function with one BIGINT parameter. The bind callback stores the argument as
-- bind data and declares the result column. The 'tableInitGlobalCallback' callback copies the bind data into
-- a global state. The exec callback takes the state one time. Thus the first chunk has the rows and the
-- next chunk is empty. An empty chunk ends the scan.
--
-- > tableDefinition :: R.TableCallbacks
-- > tableDefinition = (R.tableCallbacks bind execute){R.tableInitGlobalCallback = Just initialize}
-- >   where
-- >     bind input result context = do
-- >       amount <- bracket (R.output (c_duckdb_v2_function_bind_get_arg_value input 0)) (R.destroy c_duckdb_v2_value_destroy) \value ->
-- >         R.output (c_duckdb_v2_value_get_bigint value)
-- >       R.setCallbackState (c_duckdb_v2_function_bind_set_bind_data input) (amount :: Int64)
-- >       factory <- R.output (c_duckdb_v2_context_get_factory context)
-- >       R.withTypeDeclaration factory bigint \dtype ->
-- >         R.withText "amount" \name nameLength -> R.checked (c_duckdb_v2_table_function_bind_add_result_column result name nameLength dtype)
-- >     initialize info _ = do
-- >       amount <- R.getCallbackState (c_duckdb_v2_data_source_init_global_get_bind_data info)
-- >       state <- newIORef (Just (amount :: Int64))
-- >       R.setCallbackState (c_duckdb_v2_data_source_init_global_set_global_state info) state
-- >     execute info _ = do
-- >       state <- R.getCallbackState (c_duckdb_v2_data_source_exec_get_global_state info) :: IO (IORef (Maybe Int64))
-- >       amount <- atomicModifyIORef' state (\value -> (Nothing, value))
-- >       chunk <- R.output (c_duckdb_v2_data_source_exec_get_output_chunk info)
-- >       vector <- R.output (c_duckdb_v2_data_chunk_get_vector chunk 0)
-- >       writeIntegers vector (maybe [] (\count -> [42 .. 41 + count]) amount)
-- >
-- > withConnection ":memory:" \connection -> do
-- >   let count = (R.parameter "count" bigint){R.parameterDefault = Just (R.defaultValue (3 :: Int64))}
-- >   R.registerTableFunction connection "managed_scan" [count] tableDefinition
-- >   rows <- query_ connection "SELECT amount FROM managed_scan()"
-- >   print (map fromOnly rows :: [Int64]) -- [42,43,44]
registerTableFunction :: Connection -> Text -> [FunctionParameter] -> TableCallbacks -> IO ()
registerTableFunction connection name parameters callbacks = do
  validateName name
  withConnectionHandle connection \native -> withConnectionFactory native \factory ->
    registerTableFunctionWith
      (ConnectionTarget connection)
      ( \function -> do
          withText name \text textLength -> checked (c_duckdb_v2_table_function_set_name function text textLength)
          output (c_duckdb_v2_table_function_get_signature function) >>= configureFunctionSignature factory (FunctionSignature parameters Nothing)
      )
      callbacks

-- | Configure and register a managed table function on a connection or extension.
-- The configuration action borrows the builder. Do not set callbacks or user data.
registerTableFunctionWith :: RegistrationTarget -> (DuckDBV2TableFunctionHandle -> IO ()) -> TableCallbacks -> IO ()
registerTableFunctionWith target configure = registerTableFunctionWithOptionalStats target configure Nothing

-- | Configure and register a managed table function with statistics.
-- The arguments are the target, configuration action, statistics callback, and
-- execution callbacks. The configuration action must not set callbacks or user data.
-- See Note [Managed statistics callbacks].
registerTableFunctionWithStats
  :: RegistrationTarget
  -> (DuckDBV2TableFunctionHandle -> IO ())
  -> ContextCallback DuckDBV2TableFunctionStatsInfoHandle
  -> TableCallbacks
  -> IO ()
registerTableFunctionWithStats target configure stats = registerTableFunctionWithOptionalStats target configure (Just stats)

-- | Register with an optional statistics callback in the same resource owner.
registerTableFunctionWithOptionalStats
  :: RegistrationTarget
  -> (DuckDBV2TableFunctionHandle -> IO ())
  -> Maybe (ContextCallback DuckDBV2TableFunctionStatsInfoHandle)
  -> TableCallbacks
  -> IO ()
registerTableFunctionWithOptionalStats target configure stats callbacks =
  withTarget
    target
    c_duckdb_v2_table_function_create
    c_duckdb_v2_table_function_destroy
    c_duckdb_v2_connection_register_table_function
    c_duckdb_v2_extension_register_table_function
    \function register -> withDataSource target \source ->
      withCallbackResources
        (checkTargetThreads target)
        ( \allocate ->
            installAll
              [ install
                  allocate
                  DuckDBV2TableFunctionBindCallbackFn
                  (DuckDBV2TableFunctionBindCallbackFn_Aux (guardBind (tableBindCallback callbacks)))
                  (c_duckdb_v2_table_function_set_bind_callback function)
              , installOptional (tableInitGlobalCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2DataSourceInitGlobalCallbackFn
                    (DuckDBV2DataSourceInitGlobalCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_data_source_set_init_global_callback source)
              , installOptional (tableInitLocalCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2DataSourceInitLocalCallbackFn
                    (DuckDBV2DataSourceInitLocalCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_data_source_set_init_local_callback source)
              , install
                  allocate
                  DuckDBV2DataSourceExecCallbackFn
                  (DuckDBV2DataSourceExecCallbackFn_Aux (guardContext (tableExecCallback callbacks)))
                  (c_duckdb_v2_data_source_set_exec_callback source)
              , installOptional (tableProgressCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2DataSourceProgressCallbackFn
                    (DuckDBV2DataSourceProgressCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_data_source_set_progress_callback source)
              , installOptional (tableFilterPushdownCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2TableFunctionFilterPushdownCallbackFn
                    (DuckDBV2TableFunctionFilterPushdownCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_table_function_set_filter_pushdown_callback function)
              , installOptional (tablePartitionDataCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2DataSourcePartitionDataCallbackFn
                    (DuckDBV2DataSourcePartitionDataCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_data_source_set_partition_data_callback source)
              , installOptional (tablePartitioningCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2TableFunctionPartitioningCallbackFn
                    (DuckDBV2TableFunctionPartitioningCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_table_function_set_partitioning_callback function)
              , installOptional (tableClaimBatchCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2DataSourceClaimBatchCallbackFn
                    (DuckDBV2DataSourceClaimBatchCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_data_source_set_claim_batch_callback source)
              , installOptional (tableGetBindInfoCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2TableFunctionGetBindInfoCallbackFn
                    (DuckDBV2TableFunctionGetBindInfoCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_table_function_set_get_bind_info_callback function)
              , installOptional (tableToStringCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2TableFunctionToStringCallbackFn
                    (DuckDBV2TableFunctionToStringCallbackFn_Aux \info err -> runCallback err (callback info))
                    (c_duckdb_v2_table_function_set_to_string_callback function)
              , installOptional (tableMetricsCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2DataSourceMetricsCallbackFn
                    (DuckDBV2DataSourceMetricsCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_data_source_set_metrics_callback source)
              , installOptional stats $ \callback ->
                  install
                    allocate
                    DuckDBV2TableFunctionStatsCallbackFn
                    (DuckDBV2TableFunctionStatsCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_table_function_set_stats_callback function)
              ]
        )
        (attachOpaque (c_duckdb_v2_table_function_set_user_data function))
        \installCallbacks -> do
          checked (c_duckdb_v2_table_function_set_projection_pushdown function (if tableProjectionPushdown callbacks then 1 else 0))
          configure function
          installCallbacks
          checked (c_duckdb_v2_table_function_set_data_source function source)
          register

-- | Register a table in-out function. For an input of a table, the parameters
-- can be named parameters only: DuckDB adds the table as the positional
-- parameter.
registerTableInOutFunction :: Connection -> Text -> [FunctionParameter] -> OperatorCallbacks -> IO ()
registerTableInOutFunction connection name parameters callbacks = do
  validateName name
  withConnectionHandle connection \native -> withConnectionFactory native \factory ->
    registerTableInOutFunctionWith
      (ConnectionTarget connection)
      ( \function -> do
          withText name \text textLength -> checked (c_duckdb_v2_table_function_set_name function text textLength)
          output (c_duckdb_v2_table_function_get_signature function) >>= configureFunctionSignature factory (FunctionSignature parameters Nothing)
      )
      callbacks

-- | Configure and register a table in-out function on a connection or
-- extension. The configuration action borrows the builder. Do not set callbacks
-- or user data.
registerTableInOutFunctionWith :: RegistrationTarget -> (DuckDBV2TableFunctionHandle -> IO ()) -> OperatorCallbacks -> IO ()
registerTableInOutFunctionWith target configure callbacks =
  withTarget
    target
    c_duckdb_v2_table_function_create
    c_duckdb_v2_table_function_destroy
    c_duckdb_v2_connection_register_table_function
    c_duckdb_v2_extension_register_table_function
    \function register -> withOperator target \operator ->
      withCallbackResources
        (checkTargetThreads target)
        ( \allocate ->
            installAll
              [ install
                  allocate
                  DuckDBV2TableFunctionBindCallbackFn
                  (DuckDBV2TableFunctionBindCallbackFn_Aux (guardBind (operatorBindCallback callbacks)))
                  (c_duckdb_v2_table_function_set_bind_callback function)
              , installOptional (operatorInitGlobalCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2OperatorInitGlobalCallbackFn
                    (DuckDBV2OperatorInitGlobalCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_operator_set_init_global_callback operator)
              , installOptional (operatorInitLocalCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2OperatorInitLocalCallbackFn
                    (DuckDBV2OperatorInitLocalCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_operator_set_init_local_callback operator)
              , install
                  allocate
                  DuckDBV2OperatorExecuteCallbackFn
                  (DuckDBV2OperatorExecuteCallbackFn_Aux (guardContext (operatorExecuteCallback callbacks)))
                  (c_duckdb_v2_operator_set_execute_callback operator)
              , installOptional (operatorFinalizeCallback callbacks) $ \callback ->
                  install
                    allocate
                    DuckDBV2OperatorFinalizeCallbackFn
                    (DuckDBV2OperatorFinalizeCallbackFn_Aux (guardContext callback))
                    (c_duckdb_v2_operator_set_finalize_callback operator)
              ]
        )
        (attachOpaque (c_duckdb_v2_table_function_set_user_data function))
        \installCallbacks -> do
          configure function
          installCallbacks
          checked (c_duckdb_v2_table_function_set_operator function operator (operatorInput callbacks))
          register

-- | Register a cast from the first type to the second. 'Nothing' keeps
-- DuckDB's default implicit cast cost. The callback has one scalar
-- argument. Its mode distinguishes @CAST@ from @TRY_CAST@. DuckDB can pass a
-- null context when it executes the cast to maintain an index.
--
-- A type from @CREATE TYPE name AS base@ is an alias for the base type. A
-- type from 'registerCustomType' keeps its name. See 'TypeDeclaration'.
-- A cast applies on each connection of the instance. A second registration
-- of the same pair succeeds and keeps the first cast.
--
-- In the @TRY_CAST@ mode, write NULL to the rows that cannot convert and
-- finish writing the batch before raising the error. DuckDB keeps the rows
-- the callback wrote. See Note [The error code of a failed cast].
--
-- > withConnection ":memory:" \connection -> do
-- >   R.registerCustomType connection "managed_copy" bigint
-- >   R.registerCast connection bigint (R.TypeExpression "managed_copy") Nothing \_ info _ -> do
-- >     count <- R.output (c_duckdb_v2_scalar_function_exec_get_row_count info)
-- >     values <- R.output (c_duckdb_v2_scalar_function_exec_get_arg info 0) >>= readIntegers (fromIntegral count)
-- >     result <- R.output (c_duckdb_v2_scalar_function_exec_get_result info)
-- >     writeIntegers result values
-- >   rows <- query_ connection "SELECT CAST(i::BIGINT AS managed_copy)::BIGINT FROM range(3) t(i)"
-- >   print (map fromOnly rows :: [Int64]) -- [0,1,2]
registerCast
  :: Connection
  -> TypeDeclaration
  -> TypeDeclaration
  -> Maybe Int64
  -> (DuckDBV2CastMode -> ContextCallback DuckDBV2ScalarFunctionExecInfoHandle)
  -> IO ()
registerCast connection = registerCastWith (ConnectionTarget connection)

-- | Register a cast on a connection or extension. The types, cost, and
-- callback follow the contract of 'registerCast'.
registerCastWith
  :: RegistrationTarget
  -> TypeDeclaration
  -> TypeDeclaration
  -> Maybe Int64
  -> (DuckDBV2CastMode -> ContextCallback DuckDBV2ScalarFunctionExecInfoHandle)
  -> IO ()
registerCastWith target source destination implicitCost execute =
  withRegistrationFactory target \factory ->
    withTypeDeclaration factory source \sourceType ->
      withTypeDeclaration factory destination \destinationType ->
        withTarget
          target
          c_duckdb_v2_cast_function_create
          c_duckdb_v2_cast_function_destroy
          c_duckdb_v2_connection_register_cast_function
          c_duckdb_v2_extension_register_cast_function
          \cast register -> do
            checkTargetThreads target
            checked (c_duckdb_v2_cast_function_set_source_type cast sourceType)
            checked (c_duckdb_v2_cast_function_set_target_type cast destinationType)
            forM_ implicitCost $ checked . c_duckdb_v2_cast_function_set_implicit_cast_cost cast
            let setImplementation setter mode =
                  bracket (output (c_duckdb_v2_scalar_function_create factory)) (destroy c_duckdb_v2_scalar_function_destroy) \function -> do
                    withText "duckdb_simple_cast" \name nameLength ->
                      checked (c_duckdb_v2_scalar_function_set_name function name nameLength)
                    signature <- output (c_duckdb_v2_scalar_function_get_signature function)
                    withText "value" \name nameLength ->
                      checked (c_duckdb_v2_function_signature_add_parameter signature name nameLength sourceType nullHandle DuckDBV2FunctionParameterKindStandard)
                    checked (c_duckdb_v2_function_signature_set_return_type signature destinationType)
                    -- The cast copies the scalar function. The copy shares
                    -- the user data that owns the callback pointer.
                    withCallbackResources
                      (pure ())
                      ( \allocate ->
                          install
                            allocate
                            DuckDBV2ScalarFunctionExecCallbackFn
                            (DuckDBV2ScalarFunctionExecCallbackFn_Aux \info context err -> runCallbackWith DuckDBV2ErrorTypeMismatch err (execute mode info context))
                            (c_duckdb_v2_scalar_function_set_exec_callback function)
                      )
                      (attachOpaque (c_duckdb_v2_scalar_function_set_user_data function))
                      \installCallback -> do
                        installCallback
                        checked (setter cast function)
            setImplementation c_duckdb_v2_cast_function_set_function DuckDBV2CastModeNormal
            setImplementation c_duckdb_v2_cast_function_set_try_function DuckDBV2CastModeTry
            register

{- Note [The error code of a failed cast]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A cast callback maps each exception to ErrorTypeMismatch. This error aborts an
explicit transaction under each transaction invalidation policy. It keeps the
text of the exception. TRY(CAST(...)) does not catch this error.

TRY_CAST keeps the result vector that the callback wrote and discards the
error. The error indicates that at least one row did not convert. The callback
writes NULL to those rows and writes the result for each other row before it
reports the error. Some result types start with zero values for unwritten rows.
-}

-- | Register a custom type with a native base type. Casts are registered separately.
registerCustomType :: Connection -> Text -> TypeDeclaration -> IO ()
registerCustomType connection = registerCustomTypeOn (ConnectionTarget connection)

-- | Register a custom type with a native base type on a connection or a
-- loading extension. The name must not be empty and must not contain NUL.
registerCustomTypeOn :: RegistrationTarget -> Text -> TypeDeclaration -> IO ()
registerCustomTypeOn target name baseType = do
  validateName name
  withRegistrationFactory target \factory ->
    registerCustomTypeWith target \custom -> do
      withText name \text textLength -> checked (c_duckdb_v2_custom_type_set_name custom text textLength)
      withTypeDeclaration factory baseType $ checked . c_duckdb_v2_custom_type_set_base_type custom

-- | Configure and register a custom type on a connection or extension.
-- The configuration action borrows the builder.
registerCustomTypeWith :: RegistrationTarget -> (DuckDBV2CustomTypeHandle -> IO ()) -> IO ()
registerCustomTypeWith target configure =
  withTarget
    target
    c_duckdb_v2_custom_type_create
    c_duckdb_v2_custom_type_destroy
    c_duckdb_v2_connection_register_custom_type
    c_duckdb_v2_extension_register_custom_type
    \custom register ->
      configure custom >> register

-- | Configure and register a macro of a loading extension. The configuration
-- action borrows the builder. It can set the name, the body, the signature, and
-- the documentation. DuckDB keeps copies after this action returns. The V2 API
-- registers a macro only for an extension. A connection target raises an
-- @SQLError@ before a native call. Use SQL @CREATE MACRO@ on a connection.
registerMacroFunctionWith :: RegistrationTarget -> MacroFunctionType -> (DuckDBV2MacroFunctionHandle -> IO ()) -> IO ()
registerMacroFunctionWith target kind configure = case target of
  ConnectionTarget _ -> throwInvalidArgument "the V2 API registers a macro only for an extension; use CREATE MACRO on a connection"
  ExtensionTarget extension context ->
    withContextFactory context \factory ->
      bracket (output (c_duckdb_v2_macro_function_create factory (macroFunctionTypeToNative kind))) (destroy c_duckdb_v2_macro_function_destroy) \function -> do
        configure function
        checked (c_duckdb_v2_extension_register_macro_function extension function)

-- | Register a connection-local replacement scan. It precedes instance scans.
registerReplacementScan :: Connection -> ContextCallback DuckDBV2ReplacementScanInfoHandle -> IO ()
registerReplacementScan connection = registerReplacementScanOn (ConnectionTarget connection)

-- | Register a managed replacement scan on a connection or loading extension.
-- Extension scans belong to the instance.
registerReplacementScanOn :: RegistrationTarget -> ContextCallback DuckDBV2ReplacementScanInfoHandle -> IO ()
registerReplacementScanOn target callback =
  withTarget
    target
    c_duckdb_v2_replacement_scan_create
    c_duckdb_v2_replacement_scan_destroy
    c_duckdb_v2_connection_register_replacement_scan
    c_duckdb_v2_extension_register_replacement_scan
    (configureScan (checkTargetThreads target) callback)

-- | Register an instance-wide replacement scan. It is shared by its connections.
-- Register the scan before a connection runs a query. Registration while another
-- connection binds a query is not thread safe.
registerInstanceReplacementScan :: Instance -> ContextCallback DuckDBV2ReplacementScanInfoHandle -> IO ()
registerInstanceReplacementScan instance' callback = withInstanceHandle instance' $ \native ->
  withInstanceFactory native $ \factory ->
    bracket (output (c_duckdb_v2_replacement_scan_create factory)) (destroy c_duckdb_v2_replacement_scan_destroy) $ \scan ->
      configureScan
        (checkQueryThreads (output (c_duckdb_v2_instance_get_config native)))
        callback
        scan
        (checked (c_duckdb_v2_instance_register_replacement_scan native scan))

-- | Store Haskell state in a native-owned bind, global, local, or init data slot.
-- Pass the corresponding native opaque setter. Do not use registration user data.
-- This helper uses native default equality. Use raw opaque callbacks for custom equality.
-- Transfer a value at most once to each native state slot. In DuckDB, a
-- setter for init data, batch data, global state, or local state does not release
-- a pointer that it replaces. See Note [Callback ownership] in
-- <src/Database.DuckDB.Simple.Callback.html Database.DuckDB.Simple.Callback>. Store an @IORef@ or another mutable state
-- cell when the callback must change its state.
--
-- > R.setCallbackState (c_duckdb_v2_function_bind_set_bind_data input) (amount :: Int64)
setCallbackState :: (Typeable a) => (Ptr DuckDBV2Opaque -> Ptr DuckDBV2ErrorInfoHandle -> IO DuckDBV2Error) -> a -> IO ()
setCallbackState setter = transferCallbackState (attachOpaque setter) . toDyn

-- | Read state previously stored with 'setCallbackState'.
-- Pass the corresponding native pointer getter. A missing state or a state of
-- another type raises an error.
--
-- > amount <- R.getCallbackState (c_duckdb_v2_data_source_init_global_get_bind_data info) :: IO Int64
getCallbackState :: forall a. (Typeable a) => (Ptr (Ptr Void) -> Ptr DuckDBV2ErrorInfoHandle -> IO DuckDBV2Error) -> IO a
getCallbackState getter = do
  stored <- readCallbackState getter
  case fromDynamic stored of
    Just value -> pure value
    Nothing ->
      throwIO
        ( SQLError
            ( "duckdb-simple: callback state has type "
                <> Text.pack (show (dynTypeRep stored))
                <> ", not "
                <> Text.pack (show (typeRep (Proxy @a)))
            )
            Nothing
            Nothing
            Nothing
        )

-- | Construct a type through a borrowed factory, borrow it for an action, and
-- release it on every exit path. The factory can come from a connection or from
-- an extension context.
--
-- > R.withTypeDeclaration factory bigint $ R.checked . c_duckdb_v2_cast_function_set_source_type function
withTypeDeclaration :: DuckDBV2FactoryHandle -> TypeDeclaration -> (DuckDBV2LogicalTypeHandle -> IO a) -> IO a
withTypeDeclaration factory declaration = bracket acquire destroyLogicalType
  where
    acquire = case declaration of
      StructuredType rep -> logicalTypeFromRep factory rep
      TypeExpression sql -> withText sql (\text textLength -> output (c_duckdb_v2_factory_create_type_from_text factory text textLength))

-- | Add parameters and an optional return type to a borrowed native signature.
-- Types and defaults use the borrowed factory. The factory can come from a
-- connection or from an extension context.
-- Get the signature from the builder:
--
-- > R.output (c_duckdb_v2_scalar_function_get_signature function)
-- >   >>= R.configureFunctionSignature factory (R.FunctionSignature [R.parameter "value" bigint] (Just bigint))
configureFunctionSignature :: DuckDBV2FactoryHandle -> FunctionSignature -> DuckDBV2FunctionSignatureHandle -> IO ()
configureFunctionSignature factory FunctionSignature{signatureParameters, signatureReturnType} signature = do
  forM_ signatureParameters $ \FunctionParameter{parameterName, parameterType, parameterDefault, parameterKind} ->
    withText parameterName $ \name nameLength ->
      withTypeDeclaration factory parameterType $ \dtype ->
        case parameterDefault of
          Nothing -> checked (c_duckdb_v2_function_signature_add_parameter signature name nameLength dtype nullHandle parameterKind)
          Just (DefaultValue make) -> bracket (make factory) destroyValue $ \native ->
            checked (c_duckdb_v2_function_signature_add_parameter signature name nameLength dtype native parameterKind)
  forM_ signatureReturnType $ \dtype ->
    withTypeDeclaration factory dtype $ checked . c_duckdb_v2_function_signature_set_return_type signature

-- | Set the callback of a replacement scan builder, and then run the
-- registration action. The user data of the scan releases the callback pointer.
configureScan
  :: IO () -> ContextCallback DuckDBV2ReplacementScanInfoHandle -> DuckDBV2ReplacementScanHandle -> IO () -> IO ()
configureScan checkRuntime callback scan register =
  withCallbackResources
    checkRuntime
    ( \allocate ->
        install
          allocate
          DuckDBV2ReplacementScanCallbackFn
          (DuckDBV2ReplacementScanCallbackFn_Aux (guardContext callback))
          (c_duckdb_v2_replacement_scan_set_callback scan)
    )
    (attachOpaque (c_duckdb_v2_replacement_scan_set_user_data scan))
    \installCallback -> installCallback >> register

-- | Run a callback that gets no context. An exception becomes a native error.
guardCallback :: (info -> IO ()) -> info -> Ptr DuckDBV2ErrorInfoHandle -> IO ()
guardCallback action info err = runCallback err (action info)

-- | Run a bind callback. An exception becomes a native error.
guardBind
  :: BindCallback result -> DuckDBV2FunctionBindInfoHandle -> result -> DuckDBV2ContextHandle -> Ptr DuckDBV2ErrorInfoHandle -> IO ()
guardBind action info result context err = runCallback err (action info result context)

-- | Reject an empty registration name and a name that contains NUL.
validateName :: Text -> IO ()
validateName name =
  when (Text.null name || Text.any (== '\0') name) $
    throwInvalidArgument "registration name must be nonempty and must not contain NUL"
