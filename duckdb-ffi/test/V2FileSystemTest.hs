module V2FileSystemTest (tests) where

import Control.Exception (bracket, finally)
import Control.Monad (forM_)
import Data.Coerce (coerce)
import Database.DuckDB.FFI.V2
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.String (peekCStringLen, withCString)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (withArrayLen)
import Foreign.Ptr (nullPtr)
import Foreign.Storable (poke)
import System.IO (hClose, hPutStr, openBinaryTempFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import V2Test (checked, output, removeTestFile, withHandle, withInstance, withView)

tests :: TestTree
tests =
  testGroup
    "DuckDB V2 file system"
    [ testCase "the instance file system opens files with metadata that copies and replaces values" testInstanceFileSystem
    , testCase "file open rejects invalid flags and positioned reads report short counts at EOF" testFileFailures
    ]

testInstanceFileSystem :: IO ()
testInstanceFileSystem =
  bracket
    ( do
        (path, handle) <- openBinaryTempFile "." "duckdb-v2-instance"
        hPutStr handle contents
        hClose handle
        pure path
    )
    (\path -> withCString path $ \name -> removeTestFile name >>= (@?= 0))
    ( \path -> withInstance $ \instanceHandle -> do
        fileSystem <- output (c_duckdb_v2_instance_get_file_system instanceHandle)
        assertBool "the file system is non-null" (fileSystem /= coerce nullPtr)
        factory <- output (c_duckdb_v2_instance_get_factory instanceHandle)
        withHandle c_duckdb_v2_file_metadata_create c_duckdb_v2_file_metadata_destroy $ \metadata -> do
          view <- output (c_duckdb_v2_file_metadata_as_view metadata)
          withView "v2_unknown_hint" $ \name nameLen -> do
            -- The metadata copies each value, so the test destroys the value at once.
            forM_ [1, 2] $ \hint ->
              withHandle (c_duckdb_v2_value_create_bigint factory hint) c_duckdb_v2_value_destroy $ \value ->
                checked (c_duckdb_v2_file_metadata_set_value metadata name nameLen value)
            withHandle (c_duckdb_v2_file_metadata_view_get_value view name nameLen) c_duckdb_v2_value_destroy $ \value ->
              output (c_duckdb_v2_value_get_bigint value) >>= (@?= 2)
          -- A file system ignores a value that it does not recognise.
          withOpenFlags [DuckDBV2FileFlagRead] $ \flags flagCount ->
            withView path $ \name nameLen ->
              withHandle (c_duckdb_v2_file_system_open fileSystem name nameLen flags flagCount view) c_duckdb_v2_file_destroy $ \file -> do
                output (c_duckdb_v2_file_size file) >>= (@?= fromIntegral (length contents))
                allocaBytes (length contents) $ \buffer -> do
                  output (c_duckdb_v2_file_read_at file buffer (fromIntegral (length contents)) 0) >>= (@?= fromIntegral (length contents))
                  peekCStringLen (coerce buffer, length contents) >>= (@?= contents)
    )
  where
    contents = "read through the instance"

-- | Borrow a list of flags in the representation the native open call takes.
withOpenFlags :: [DuckDBV2FileFlag] -> (ConstPtr DuckDBV2FileFlag -> DuckDBIdx -> IO a) -> IO a
withOpenFlags flags action = withArrayLen flags $ \count ptr -> action (ConstPtr ptr) (fromIntegral count)

-- | Check that a call fails. The header names no error code for it.
failed :: DuckDBV2Error -> IO ()
failed code = assertBool ("the call fails: " <> show code) (code /= DuckDBV2ErrorNone)

testFileFailures :: IO ()
testFileFailures =
  bracket
    ( do
        (path, handle) <- openBinaryTempFile "." "duckdb-v2-failures"
        hPutStr handle contents
        hClose handle
        pure path
    )
    (\path -> withCString path $ \name -> removeTestFile name >>= (@?= 0))
    ( \path -> withInstance $ \instanceHandle -> do
        fileSystem <- output (c_duckdb_v2_instance_get_file_system instanceHandle)
        let open name flags = withOpenFlags flags $ \native flagCount ->
              withView name $ \view viewLen -> alloca $ \out -> do
                poke out (coerce nullPtr)
                code <- c_duckdb_v2_file_system_open fileSystem view viewLen native flagCount (coerce nullPtr) out nullPtr
                c_duckdb_v2_file_destroy out >>= (@?= DuckDBV2ErrorNone)
                pure code
            readFlags = [DuckDBV2FileFlagRead]
            exclusive = [DuckDBV2FileFlagWrite, DuckDBV2FileFlagCreate, DuckDBV2FileFlagExclusiveCreate]
        open path [] >>= failed
        open path [DuckDBV2FileFlagInvalid] >>= failed
        open path [DuckDBV2FileFlag 99] >>= failed
        open path readFlags >>= (@?= DuckDBV2ErrorNone)
        open (path <> ".absent") readFlags >>= failed
        open path exclusive >>= failed
        let created = path <> ".created"
        (open created exclusive >>= (@?= DuckDBV2ErrorNone)) `finally` withCString created removeTestFile
        withOpenFlags readFlags $ \flags flagCount -> withView path $ \name nameLen ->
          withHandle (c_duckdb_v2_file_system_open fileSystem name nameLen flags flagCount (coerce nullPtr)) c_duckdb_v2_file_destroy $ \file ->
            allocaBytes (length contents + 1) $ \buffer -> do
              output (c_duckdb_v2_file_read_at file buffer (fromIntegral (length contents + 1)) 0) >>= (@?= fromIntegral (length contents))
              peekCStringLen (coerce buffer, length contents) >>= (@?= contents)
              output (c_duckdb_v2_file_read_at file buffer 1 (fromIntegral (length contents))) >>= (@?= 0)
    )
  where
    contents = "a short file"
