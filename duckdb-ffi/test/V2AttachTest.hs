module V2AttachTest (tests) where

import Control.Exception (bracket)
import Control.Monad (void)
import Data.Coerce (coerce)
import Database.DuckDB.FFI.V2
import Foreign.C.String (withCString)
import Foreign.C.Types (CBool (..))
import Foreign.Ptr (nullPtr)
import System.IO (hClose, openBinaryTempFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import V2Test (checked, readIntegers, removeTestFile, withHandle, withInstance, withResult, withView)

tests :: TestTree
tests =
  testGroup
    "DuckDB V2 attach options"
    [ testCase "attach options pass READ_ONLY to the attach, and an unknown option fails it" testAttachOptions
    , testCase "an attach fails for an attached path or name, and a detach fails for a name that is not attached" testAttachConflicts
    ]

-- | Set one attach option from text.
setOption :: DuckDBV2AttachOptionsHandle -> String -> String -> IO ()
setOption options key setting = withView key $ \name nameLen -> withView setting $ \value valueLen ->
  checked (c_duckdb_v2_attach_options_set options name nameLen value valueLen)

testAttachOptions :: IO ()
testAttachOptions =
  bracket
    ( do
        (path, handle) <- openBinaryTempFile "." "duckdb-v2-attach"
        hClose handle
        -- The first attach creates the database file.
        withCString path $ \name -> removeTestFile name >>= (@?= 0)
        pure path
    )
    (\path -> withCString path (void . removeTestFile))
    ( \path -> withInstance $ \instanceHandle ->
        withHandle (c_duckdb_v2_connection_create instanceHandle) c_duckdb_v2_connection_destroy $ \conn -> withView path $ \file fileLen -> do
          let attach name options = withView name $ \view viewLen ->
                checked (c_duckdb_v2_instance_attach instanceHandle view viewLen file fileLen options (CBool 0))
              detach name = withView name $ \view viewLen -> checked (c_duckdb_v2_instance_detach instanceHandle view viewLen)
              readOnly name = withResult conn ("SELECT readonly::BIGINT FROM duckdb_databases() WHERE database_name = '" <> name <> "'") readIntegers
          attach "v2_created" (coerce nullPtr)
          readOnly "v2_created" >>= (@?= [Just 0])
          detach "v2_created"
          withHandle (c_duckdb_v2_attach_options_create instanceHandle) c_duckdb_v2_attach_options_destroy $ \options -> do
            -- The key is case-insensitive, and the second value for the key replaces the first.
            setOption options "read_only" "false"
            setOption options "READ_ONLY" "true"
            attach "v2_read_only" options
            readOnly "v2_read_only" >>= (@?= [Just 1])
            detach "v2_read_only"
          withHandle (c_duckdb_v2_attach_options_create instanceHandle) c_duckdb_v2_attach_options_destroy $ \options -> do
            setOption options "v2_no_such_option" "1"
            withView "v2_unknown" $ \name nameLen -> do
              code <- c_duckdb_v2_instance_attach instanceHandle name nameLen file fileLen options (CBool 0) nullPtr
              assertBool "an unknown option fails the attach" (code /= DuckDBV2ErrorNone)
            readOnly "v2_unknown" >>= (@?= [])
          -- READ_ONLY takes a boolean. The text "maybe" does not cast to one.
          withHandle (c_duckdb_v2_attach_options_create instanceHandle) c_duckdb_v2_attach_options_destroy $ \options -> do
            setOption options "READ_ONLY" "maybe"
            withView "v2_ill_typed" $ \name nameLen -> do
              code <- c_duckdb_v2_instance_attach instanceHandle name nameLen file fileLen options (CBool 0) nullPtr
              assertBool "an ill-typed option fails the attach" (code /= DuckDBV2ErrorNone)
            readOnly "v2_ill_typed" >>= (@?= [])
    )

testAttachConflicts :: IO ()
testAttachConflicts =
  bracket
    ( do
        (path, handle) <- openBinaryTempFile "." "duckdb-v2-conflict"
        hClose handle
        withCString path $ \name -> removeTestFile name >>= (@?= 0)
        pure path
    )
    (\path -> withCString path (void . removeTestFile))
    ( \path -> withInstance $ \instanceHandle -> withView path $ \file fileLen -> withView ":memory:" $ \memory memoryLen -> do
        let attach name target targetLen = withView name $ \view viewLen -> c_duckdb_v2_instance_attach instanceHandle view viewLen target targetLen (coerce nullPtr) (CBool 0) nullPtr
            detach name = withView name $ \view viewLen -> c_duckdb_v2_instance_detach instanceHandle view viewLen nullPtr
        attach "v2_first" file fileLen >>= (@?= DuckDBV2ErrorNone)
        attach "v2_second" file fileLen >>= (@?= DuckDBV2ErrorResourceInUse)
        attach "v2_second" memory memoryLen >>= (@?= DuckDBV2ErrorNone)
        attach "v2_first" memory memoryLen >>= \code -> assertBool ("an attached name fails the attach: " <> show code) (code /= DuckDBV2ErrorNone)
        detach "v2_second" >>= (@?= DuckDBV2ErrorNone)
        detach "v2_first" >>= (@?= DuckDBV2ErrorNone)
        detach "v2_first" >>= (@?= DuckDBV2ErrorInputInvalid)
        -- Attach options belong to the instance that created them.
        withInstance $ \other -> do
          let attachWith owner = withHandle (c_duckdb_v2_attach_options_create owner) c_duckdb_v2_attach_options_destroy $ \options ->
                withView "v2_owned" $ \name nameLen -> c_duckdb_v2_instance_attach instanceHandle name nameLen memory memoryLen options (CBool 0) nullPtr
          attachWith other >>= \code -> assertBool ("options of another instance fail the attach: " <> show code) (code /= DuckDBV2ErrorNone)
          attachWith instanceHandle >>= (@?= DuckDBV2ErrorNone)
          detach "v2_owned" >>= (@?= DuckDBV2ErrorNone)
    )
