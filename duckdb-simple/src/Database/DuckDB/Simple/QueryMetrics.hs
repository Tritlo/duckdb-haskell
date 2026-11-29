{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Database.DuckDB.Simple.QueryMetrics
-- Description : Copied query profiles.
--
-- Returned values do not retain native snapshot handles.
module Database.DuckDB.Simple.QueryMetrics (
  QueryMetrics (..),
  enableProfiling,
  queryMetrics,
  profilingInformation,
) where

import Control.Exception (bracket)
import Control.Monad (forM, when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import Database.DuckDB.Simple.Callback (runCallback)
import Database.DuckDB.Simple.FromField (FieldValue)
import Database.DuckDB.Simple.Internal (Connection, connectionInstance, instanceCastFactory, withConnectionHandle)
import Database.DuckDB.Simple.Materialize (ReadFactory (..), materializeValue)
import Database.DuckDB.Simple.Native
import Foreign.Ptr (freeHaskellFunPtr, nullPtr)
import HsBindgen.Runtime.Support.FunPtr (toFunPtr)

-- | One query or operator node. Metric order is unspecified. Any metric or
-- operator can be absent. Native V2 reports numeric metrics only.
-- Values and child nodes use Haskell-owned storage.
data QueryMetrics = QueryMetrics
  { metricsNodeName :: Text
  , metricsValues :: [(Text, FieldValue)]
  , metricsChildren :: [QueryMetrics]
  }
  deriving (Eq, Show)

-- | Enable or disable profiling for later queries on this connection.
-- Enabling sets the native @enable_profiling@ option to @no_output@. DuckDB then
-- collects the metrics and does not print a profile. The option has the
-- session scope, so another connection to the same database keeps its own
-- setting.
enableProfiling :: Connection -> Bool -> IO ()
enableProfiling connection enabled = withConnectionHandle connection \native -> do
  when enabled do
    config <- output (c_duckdb_v2_connection_get_config native)
    withText "enable_profiling" \name nameLength -> withText "no_output" \value valueLength ->
      checked (c_duckdb_v2_config_set_option_text config name nameLength value valueLength DuckDBV2SettingScopeDefault)
  checked (c_duckdb_v2_connection_enable_profiling native (if enabled then 1 else 0))

-- | Copy the profile of the last completed query. Drain or close any active
-- result first. The returned snapshot does not change when later queries run.
-- Without profiling, the root has no metrics and no children. The function
-- releases all native snapshot and value handles before it returns.
queryMetrics :: Connection -> IO QueryMetrics
queryMetrics connection = withConnectionHandle connection \native ->
  bracket (output (c_duckdb_v2_connection_get_query_metrics native)) (destroy c_duckdb_v2_query_metrics_destroy) \snapshot -> do
    casts <- instanceCastFactory (connectionInstance connection)
    root <- output (c_duckdb_v2_query_metrics_get_root snapshot)
    copyNode (materializeValue (InstanceFactory casts)) root
  where
    copyNode readValue node = do
      name <- outputText (c_duckdb_v2_query_metrics_node_get_name node)
      metricCount <- output (c_duckdb_v2_query_metrics_node_get_metric_count node)
      metrics <- forM (indices metricCount) \index -> do
        key <- outputText (c_duckdb_v2_query_metrics_node_get_metric_name node index)
        value <- bracket (output (c_duckdb_v2_query_metrics_node_get_metric_value node index)) (destroy c_duckdb_v2_value_destroy) readValue
        pure (key, value)
      childCount <- output (c_duckdb_v2_query_metrics_node_get_child_count node)
      children <- forM (indices childCount) \index ->
        output (c_duckdb_v2_query_metrics_node_get_child node index) >>= copyNode readValue
      pure (QueryMetrics name metrics children)

-- | Render the profile of the last profiled query as the profiler of DuckDB
-- prints it. The text has the query, its metrics, and its operator tree. The
-- second argument names the format: @json@, @text@, @query_tree@,
-- @query_tree_optimizer@, @html@, @graphviz@, @yaml@, @mermaid@, or
-- @no_output@, which renders nothing. An empty format selects the format of the
-- @enable_profiling@ option, or a query tree when that option is @no_output@.
-- An unknown format raises t'SQLError'. Without profiling, the text is the note
-- of DuckDB that profiling is disabled. Drain or close any active result first.
profilingInformation :: Connection -> Text -> IO Text
profilingInformation connection format = withConnectionHandle connection \native -> do
  pieces <- newIORef []
  bracket
    (toFunPtr (DuckDBV2TextSinkFn_Aux \text count _ err -> runCallback err (readText text count >>= \piece -> modifyIORef' pieces (piece :))))
    freeHaskellFunPtr
    \sink -> withText format \name nameLength ->
      checked (c_duckdb_v2_connection_get_profiling_information native name nameLength (DuckDBV2TextSinkFn sink) nullPtr)
  Text.concat . reverse <$> readIORef pieces
