{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module V2Test (
  argCounts,
  borrowedOpaque,
  callbackGuard,
  checked,
  consume,
  errorText,
  countCall,
  eachPartRequired,
  expectCallbackFailure,
  failOnPurpose,
  fillDocs,
  output,
  outputBytes,
  outputRaw,
  outputView,
  readArgument,
  readIntegers,
  readView,
  record,
  removeTestFile,
  statementError,
  statementFails,
  tests,
  withBytes,
  withCastScalar,
  withConnection,
  withFactory,
  withHandle,
  withInstance,
  withResult,
  withStatement,
  withType,
  useDataSource,
  withNames,
  withView,
) where

import Control.Exception (SomeException, bracket, catch, finally, throwIO)
import Control.Monad (forM, forM_, unless, void)
import Data.Bits (testBit)
import Data.Coerce (Coercible, coerce)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.List (isInfixOf)
import Data.Proxy (Proxy (..))
import Data.Void (Void)
import Data.Word (Word64, Word8)
import Database.DuckDB.FFI.V2
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.String (CString, peekCStringLen, withCString, withCStringLen)
import Foreign.C.Types (CBool (..), CChar, CInt (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes, free, malloc)
import Foreign.Marshal.Array (peekArray, withArray, withArrayLen)
import Foreign.Marshal.Utils (fillBytes, with)
import Foreign.Ptr (Ptr, castPtr, freeHaskellFunPtr, nullFunPtr, nullPtr)
import Foreign.Storable (Storable (..))
import GHC.Records (getField)
import GHC.Stack (HasCallStack)
import HsBindgen.Runtime.Prelude (fromFunPtr, staticSizeOf, toFunPtr)
import HsBindgen.Runtime.PtrConst (PtrConst)
import System.IO (hClose, openBinaryTempFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "DuckDB V2"
    [ testCase "environment refuses destruction while an instance is alive" testEnvironment
    , testCase "streamed query exposes schema, selection and validity" testQuery
    , testCase "statement binding exposes output and parameter schemas" testBind
    , testCase "live results reject another execution and cancellation releases the cursor" testCancellation
    , testCase "prepared execution binds named values repeatedly" testPrepared
    , testCase "length-delimited strings retain interior null bytes" testStrings
    , testCase "numeric structures round-trip through values" testNumericStructures
    , testCase "result errors own their diagnostic text" testError
    , testCase "scalar callbacks write result vectors" testScalar
    , testCase "table callbacks own scan state after the builder is destroyed" testTable
    , testCase "aggregate callbacks traverse grouped state arrays" testAggregate
    , testCase "custom catalog types invoke registered cast callbacks" testCast
    , testCase "writable vectors expose constants, sequences, nulls and string storage" testVectorMutation
    , testCase "connection options distinguish session and global settings" testOptions
    , testCase "COPY callbacks consume input and release their owned state" testCopy
    , testCase "native file I/O preserves positions and closes owned handles" testFileSystem
    , testCase "callback logging respects the connection log configuration" testLogging
    , testCase "native C text sink receives the rendered result" testTextSink
    , testCase "Arrow stream transfers result ownership and yields rows" testArrow
    ]

checked :: (HasCallStack) => (Ptr DuckDBV2ErrorInfoHandle -> IO DuckDBV2Error) -> IO ()
checked action = alloca $ \err -> do
  poke err (coerce nullPtr)
  code <- action err
  info <- peek err
  message <-
    if info == coerce nullPtr
      then pure ""
      else alloca $ \text ->
        alloca $ \len -> do
          textCode <- c_duckdb_v2_error_info_get_text info text len
          if textCode == DuckDBV2ErrorNone
            then (,) <$> peek text <*> peek len >>= readView
            else pure ("diagnostic failed: " <> show textCode)
  void (c_duckdb_v2_error_info_destroy err)
  unless (code == DuckDBV2ErrorNone) $ assertFailure (show code <> ": " <> message)

-- | Read the text of an error.
errorText :: (HasCallStack) => DuckDBV2ErrorInfoHandle -> IO String
errorText info = alloca $ \text -> alloca $ \len -> do
  c_duckdb_v2_error_info_get_text info text len >>= (@?= DuckDBV2ErrorNone)
  (,) <$> peek text <*> peek len >>= readView

withHandle
  :: (HasCallStack, Storable a, Eq a, Coercible (Ptr Void) a)
  => (Ptr a -> Ptr DuckDBV2ErrorInfoHandle -> IO DuckDBV2Error) -> (Ptr a -> IO DuckDBV2Error) -> (a -> IO b) -> IO b
withHandle create destroy action = alloca $ \slot -> do
  poke slot (coerce nullPtr)
  checked (create slot)
  handle <- peek slot
  assertBool "created handle is non-null" (handle /= coerce nullPtr)
  action handle `finally` (destroy slot >>= (@?= DuckDBV2ErrorNone))

-- | Open an instance with two threads and an attached in-memory database.
withInstance :: (DuckDBV2InstanceHandle -> IO a) -> IO a
withInstance action =
  withHandle c_duckdb_v2_environment_create c_duckdb_v2_environment_destroy $ \env ->
    withHandle (c_duckdb_v2_instance_create env) c_duckdb_v2_instance_destroy $ \instanceHandle -> do
      config <- output (c_duckdb_v2_instance_get_config instanceHandle)
      withView "threads" $ \name nameLen -> withView "2" $ \setting settingLen ->
        checked (c_duckdb_v2_config_set_option_text config name nameLen setting settingLen DuckDBV2SettingScopeDefault)
      withView ":memory:" $ \path pathLen ->
        checked (c_duckdb_v2_instance_attach instanceHandle (coerce nullPtr) 0 path pathLen (coerce nullPtr) (CBool 1))
      action instanceHandle

withConnection :: (DuckDBV2ConnectionHandle -> IO a) -> IO a
withConnection action = withInstance $ \instanceHandle ->
  withHandle (c_duckdb_v2_connection_create instanceHandle) c_duckdb_v2_connection_destroy action

-- | Borrow a factory for the lifetime of its connection.
withFactory :: DuckDBV2ConnectionHandle -> (DuckDBV2FactoryHandle -> IO a) -> IO a
withFactory conn action = output (c_duckdb_v2_connection_get_factory conn) >>= action

-- | Create a logical type from its SQL text.
withType :: DuckDBV2FactoryHandle -> String -> (DuckDBV2LogicalTypeHandle -> IO a) -> IO a
withType factory text action = withView text $ \view viewLen ->
  withHandle (c_duckdb_v2_factory_create_type_from_text factory view viewLen) c_duckdb_v2_logical_type_destroy action

withView :: String -> (PtrConst CChar -> DuckDBIdx -> IO a) -> IO a
withView text action = withCStringLen text $ \(ptr, len) -> action (ConstPtr ptr) (fromIntegral len)

-- | Pass raw bytes as a pointer and a length, without a text encoding.
withBytes :: [Word8] -> (PtrConst CChar -> DuckDBIdx -> IO a) -> IO a
withBytes bytes action = withArrayLen bytes $ \len ptr -> action (ConstPtr (castPtr ptr)) (fromIntegral len)

readView :: (PtrConst CChar, DuckDBIdx) -> IO String
readView (ptr, len)
  | len == 0 = pure ""
  | otherwise = peekCStringLen (coerce ptr, fromIntegral len)

-- | Run a call with an output string, which is a pointer and a length, and read it as text.
outputView :: (HasCallStack) => (Ptr (PtrConst CChar) -> Ptr DuckDBIdx -> Ptr DuckDBV2ErrorInfoHandle -> IO DuckDBV2Error) -> IO String
outputView action = outputRaw action >>= readView

-- | Run a call with an output string and return its pointer and length.
outputRaw
  :: (HasCallStack)
  => (Ptr (PtrConst CChar) -> Ptr DuckDBIdx -> Ptr DuckDBV2ErrorInfoHandle -> IO DuckDBV2Error) -> IO (PtrConst CChar, DuckDBIdx)
outputRaw action = alloca $ \ptr -> alloca $ \len -> do
  checked (action ptr len)
  (,) <$> peek ptr <*> peek len

-- | Run a call with an output string and read its bytes. The text decoding of the host does not apply.
outputBytes :: (HasCallStack) => (Ptr (PtrConst CChar) -> Ptr DuckDBIdx -> Ptr DuckDBV2ErrorInfoHandle -> IO DuckDBV2Error) -> IO [Word8]
outputBytes action = alloca $ \ptr -> alloca $ \len -> do
  checked (action ptr len)
  ConstPtr bytes <- peek ptr
  count <- peek len
  peekArray (fromIntegral count) (castPtr bytes)

withStatement :: DuckDBV2ConnectionHandle -> String -> (DuckDBV2SqlStatementHandle -> IO a) -> IO a
withStatement conn sql action = withView sql $ \text textLen ->
  withHandle (c_duckdb_v2_parse_sql conn text textLen 1) c_duckdb_v2_statement_iterator_destroy $ \iterator ->
    withHandle (c_duckdb_v2_statement_iterator_next iterator) c_duckdb_v2_sql_statement_destroy action

-- | Create a data source and configure it. Then attach it to a function. The function keeps a copy, so the
-- data source ends before the function does.
useDataSource
  :: (HasCallStack)
  => DuckDBV2FactoryHandle
  -> (DuckDBV2DataSourceHandle -> Ptr DuckDBV2ErrorInfoHandle -> IO DuckDBV2Error)
  -> (DuckDBV2DataSourceHandle -> IO ())
  -> IO ()
useDataSource factory attach configure =
  withHandle (c_duckdb_v2_data_source_create factory) c_duckdb_v2_data_source_destroy $ \source -> do
    configure source
    checked (attach source)

-- | Pass names as the pointer array and the length array of the named parameters.
withNames :: [String] -> (PtrConst (PtrConst CChar) -> PtrConst DuckDBIdx -> IO a) -> IO a
withNames names action = go names []
  where
    go [] acc = withArray (reverse (map fst acc)) $ \ptrs -> withArray (reverse (map snd acc)) $ \lens -> action (ConstPtr ptrs) (ConstPtr lens)
    go (n : rest) acc = withView n $ \ptr len -> go rest ((ptr, len) : acc)

withResult :: DuckDBV2ConnectionHandle -> String -> (DuckDBV2ResultHandle -> IO a) -> IO a
withResult conn sql action = withStatement conn sql $ \statement ->
  withHandle
    (c_duckdb_v2_statement_execute conn statement (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0)
    c_duckdb_v2_result_destroy
    action

output :: (HasCallStack, Storable a) => (Ptr a -> Ptr DuckDBV2ErrorInfoHandle -> IO DuckDBV2Error) -> IO a
output action = alloca $ \slot -> checked (action slot) >> peek slot

readIntegers :: DuckDBV2ResultHandle -> IO [Maybe Int64]
readIntegers result = alloca $ \chunkSlot -> do
  poke chunkSlot (coerce nullPtr)
  checked (c_duckdb_v2_result_fetch_chunk result chunkSlot)
  chunk <- peek chunkSlot
  if chunk == coerce nullPtr
    then pure []
    else do
      rows <-
        ( do
            vector <- output (c_duckdb_v2_data_chunk_get_vector chunk 0)
            view <- output (c_duckdb_v2_vector_get_view vector)
            forM [0 .. fromIntegral (getField @"count" view) - 1] $ \i -> do
              index <-
                if getField @"sel" view == coerce nullPtr
                  then pure i
                  else fromIntegral <$> peekElemOff (coerce (getField @"sel" view) :: Ptr DuckDBV2SelT) i
              valid <-
                if getField @"validity" view == coerce nullPtr
                  then pure True
                  else do
                    word <- peekElemOff (coerce (getField @"validity" view) :: Ptr Word64) (index `div` 64)
                    pure (testBit word (index `mod` 64))
              if valid
                then Just <$> peekElemOff (coerce (getField @"data'" view)) index
                else pure Nothing
        )
          `finally` (c_duckdb_v2_data_chunk_destroy chunkSlot >>= (@?= DuckDBV2ErrorNone))
      rest <- readIntegers result
      pure (rows <> rest)

-- | Read every BIGINT of a vector. The function flattens the vector first.
readArgument :: DuckDBIdx -> DuckDBV2VectorHandle -> IO [Int64]
readArgument count vector = do
  checked (c_duckdb_v2_vector_flatten vector)
  view <- output (c_duckdb_v2_vector_get_view vector)
  forM [0 .. fromIntegral count - 1] $ \i -> do
    index <-
      if getField @"sel" view == coerce nullPtr
        then pure i
        else fromIntegral <$> peekElemOff (coerce (getField @"sel" view) :: Ptr DuckDBV2SelT) i
    peekElemOff (coerce (getField @"data'" view)) index

-- | Fetch and destroy every chunk of the result.
consume :: DuckDBV2ResultHandle -> IO ()
consume result = alloca $ \chunk -> do
  poke chunk (coerce nullPtr)
  checked (c_duckdb_v2_result_fetch_chunk result chunk)
  next <- peek chunk
  unless (next == coerce nullPtr) $ do
    c_duckdb_v2_data_chunk_destroy chunk >>= (@?= DuckDBV2ErrorNone)
    consume result

-- | Run a statement and return the code and the text of its error.
-- Execution is lazy, so the error can come from the execution or from a later fetch.
-- A statement that does not fail gives 'DuckDBV2ErrorNone' and an empty text.
statementError :: DuckDBV2ConnectionHandle -> String -> IO (DuckDBV2Error, String)
statementError conn sql = withStatement conn sql $ \statement -> alloca $ \result -> alloca $ \err -> do
  poke result (coerce nullPtr)
  poke err (coerce nullPtr)
  let fetch = alloca $ \chunk -> do
        poke chunk (coerce nullPtr)
        code <- peek result >>= \live -> c_duckdb_v2_result_fetch_chunk live chunk err
        next <- peek chunk
        if code /= DuckDBV2ErrorNone || next == coerce nullPtr
          then pure code
          else c_duckdb_v2_data_chunk_destroy chunk >>= (@?= DuckDBV2ErrorNone) >> fetch
      cleanUp = do
        c_duckdb_v2_result_destroy result >>= (@?= DuckDBV2ErrorNone)
        c_duckdb_v2_error_info_destroy err >>= (@?= DuckDBV2ErrorNone)
  flip finally cleanUp $ do
    executed <- c_duckdb_v2_statement_execute conn statement (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0 result err
    code <- if executed == DuckDBV2ErrorNone then fetch else pure executed
    info <- peek err
    message <-
      if code == DuckDBV2ErrorNone || info == coerce nullPtr
        then pure ""
        else errorText info
    pure (code, message)

testEnvironment :: IO ()
testEnvironment = alloca $ \envSlot -> do
  poke envSlot (coerce nullPtr)
  checked (c_duckdb_v2_environment_create envSlot)
  env <- peek envSlot
  withHandle (c_duckdb_v2_instance_create env) c_duckdb_v2_instance_destroy $ \_ -> do
    output (c_duckdb_v2_environment_get_instance_count env) >>= (@?= 1)
    c_duckdb_v2_environment_destroy envSlot >>= (@?= DuckDBV2ErrorResourceInUse)
    peek envSlot >>= (@?= env)
  output (c_duckdb_v2_environment_get_instance_count env) >>= (@?= 0)
  c_duckdb_v2_environment_destroy envSlot >>= (@?= DuckDBV2ErrorNone)
  peek envSlot >>= (@?= coerce nullPtr)

testQuery :: IO ()
testQuery = withConnection $ \conn ->
  withResult conn "SELECT CASE WHEN i % 3 = 0 THEN NULL ELSE i END::BIGINT AS amount FROM range(10) t(i) WHERE i % 2 = 0 ORDER BY i" $ \result -> do
    withHandle (c_duckdb_v2_result_get_schema result) c_duckdb_v2_schema_destroy $ \schema -> do
      output (c_duckdb_v2_schema_get_count schema) >>= (@?= 1)
      alloca $ \name -> alloca $ \nameLen -> do
        ty <- output (c_duckdb_v2_schema_get_field schema 0 name nameLen)
        (,) <$> peek name <*> peek nameLen >>= readView >>= (@?= "amount")
        output (c_duckdb_v2_logical_type_get_id ty) >>= (@?= DuckDBV2LogicalTypeIdBigInt)
    readIntegers result >>= (@?= [Nothing, Just 2, Just 4, Nothing, Just 8])
    readIntegers result >>= (@?= [])

testBind :: IO ()
testBind = withConnection $ \conn -> withStatement conn "SELECT $amount::BIGINT AS total" $ \statement ->
  alloca $ \parameters -> do
    poke parameters (coerce nullPtr)
    withHandle (\schema err -> c_duckdb_v2_statement_bind conn statement schema parameters err) c_duckdb_v2_schema_destroy $ \schema -> do
      output (c_duckdb_v2_schema_get_count schema) >>= (@?= 1)
      params <- peek parameters
      assertBool "parameter schema is non-null" (params /= coerce nullPtr)
      (output (c_duckdb_v2_schema_get_count params) >>= (@?= 1))
        `finally` void (c_duckdb_v2_schema_destroy parameters)

testCancellation :: IO ()
testCancellation = withConnection $ \conn -> withResult conn "SELECT i::BIGINT FROM range(100000) t(i)" $ \result -> do
  withStatement conn "SELECT 9::BIGINT" $ \statement -> alloca $ \slot -> do
    poke slot (coerce nullPtr)
    code <- c_duckdb_v2_statement_execute conn statement (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0 slot (coerce nullPtr)
    code @?= DuckDBV2ErrorResourceInUse
    peek slot >>= (@?= coerce nullPtr)
  checked (c_duckdb_v2_connection_interrupt conn)
  alloca $ \chunk -> alloca $ \status -> do
    poke chunk (coerce nullPtr)
    checked (c_duckdb_v2_result_step result chunk status)
    peek status >>= (@?= DuckDBV2ResultStepStatusCancelled)
    peek chunk >>= (@?= coerce nullPtr)
  withResult conn "SELECT 9::BIGINT" $ \second -> readIntegers second >>= (@?= [Just 9])

testPrepared :: IO ()
testPrepared = withConnection $ \conn -> withFactory conn $ \factory ->
  withStatement conn "SELECT $amount::BIGINT + 1 AS answer" $ \statement ->
    withHandle (c_duckdb_v2_prepared_statement_create conn statement (CBool 1)) c_duckdb_v2_prepared_statement_destroy $ \prepared -> do
      output (c_duckdb_v2_prepared_statement_reuses_plan prepared) >>= (@?= CBool 1)
      forM_ [40, 41] $ \amount ->
        withHandle (c_duckdb_v2_value_create_bigint factory amount) c_duckdb_v2_value_destroy $ \value ->
          withNames ["amount"] $ \names lens -> withArray [value] $ \values ->
            withHandle (c_duckdb_v2_prepared_statement_execute prepared names lens (ConstPtr values) 1) c_duckdb_v2_result_destroy $ \result ->
              readIntegers result >>= (@?= [Just (amount + 1)])

testStrings :: IO ()
testStrings = withConnection $ \conn -> withFactory conn $ \factory -> withView "alpha\0omega" $ \input inputLen ->
  withHandle (c_duckdb_v2_value_create_varchar factory input inputLen) c_duckdb_v2_value_destroy $ \value -> do
    outputView (c_duckdb_v2_value_get_varchar value) >>= (@?= "alpha\0omega")
    withStatement conn "SELECT length($text)::BIGINT" $ \statement ->
      withNames ["text"] $ \names lens -> withArray [value] $ \values ->
        withHandle (c_duckdb_v2_statement_execute conn statement names lens (ConstPtr values) 1) c_duckdb_v2_result_destroy $ \result ->
          readIntegers result >>= (@?= [Just 11])

testNumericStructures :: IO ()
testNumericStructures = withConnection $ \conn -> withFactory conn $ \factory -> do
  let huge = DuckDBV2HugeintT 0xffffffffffffffff (-7)
      unsigned = DuckDBV2UhugeintT 0xfffffffffffffffd 13
      interval = DuckDBV2IntervalT 3 (-2) 1234567
  with huge $ \ptr ->
    withHandle (c_duckdb_v2_value_create_hugeint factory (ConstPtr ptr)) c_duckdb_v2_value_destroy $ \value ->
      output (c_duckdb_v2_value_get_hugeint value) >>= (@?= huge)
  with unsigned $ \ptr ->
    withHandle (c_duckdb_v2_value_create_uhugeint factory (ConstPtr ptr)) c_duckdb_v2_value_destroy $ \value ->
      output (c_duckdb_v2_value_get_uhugeint value) >>= (@?= unsigned)
  with interval $ \ptr ->
    withHandle (c_duckdb_v2_value_create_interval factory (ConstPtr ptr)) c_duckdb_v2_value_destroy $ \value ->
      output (c_duckdb_v2_value_get_interval value) >>= (@?= interval)

testError :: IO ()
testError = withConnection $ \conn -> withStatement conn "SELECT absent_column" $ \statement -> alloca $ \result -> alloca $ \err -> do
  poke result (coerce nullPtr)
  poke err (coerce nullPtr)
  code <- c_duckdb_v2_statement_execute conn statement (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0 result err
  code @?= DuckDBV2ErrorQueryBinder
  peek result >>= (@?= coerce nullPtr)
  info <- peek err
  assertBool "failure has an owned error handle" (info /= coerce nullPtr)
  alloca $ \stored -> do
    c_duckdb_v2_error_info_get_code info stored >>= (@?= DuckDBV2ErrorNone)
    peek stored >>= (@?= code)
  message <- errorText info
  assertBool "error identifies the missing column" ("absent_column" `isInfixOf` message)
  c_duckdb_v2_error_info_destroy err >>= (@?= DuckDBV2ErrorNone)
  peek err >>= (@?= coerce nullPtr)

-- | Read the sizes of the four parts of an argument list through one getter.
argCounts
  :: (Ptr DuckDBIdx -> Ptr DuckDBIdx -> Ptr DuckDBIdx -> Ptr DuckDBIdx -> Ptr DuckDBV2ErrorInfoHandle -> IO DuckDBV2Error)
  -> IO (DuckDBIdx, DuckDBIdx, DuckDBIdx, DuckDBIdx)
argCounts getter = alloca $ \fixed -> alloca $ \variadic -> alloca $ \named -> alloca $ \kwargs -> do
  checked (getter fixed variadic named kwargs)
  (,,,) <$> peek fixed <*> peek variadic <*> peek named <*> peek kwargs

-- | Fill in borrowed documentation with a description, two examples and a category.
-- The second description replaces the first, and the second example has no title.
fillDocs :: DuckDBV2FunctionDocsHandle -> IO ()
fillDocs docs = do
  assertBool "the documentation is non-null" (docs /= coerce nullPtr)
  withView "Adds one." $ \description descriptionLen -> checked (c_duckdb_v2_function_docs_set_description docs description descriptionLen)
  withView "Replaces the description." $ \description descriptionLen -> checked (c_duckdb_v2_function_docs_set_description docs description descriptionLen)
  withView "basic" $ \title titleLen -> withView "SELECT v2_plus_one(1)" $ \example exampleLen ->
    checked (c_duckdb_v2_function_docs_add_example docs title titleLen example exampleLen)
  withView "SELECT v2_plus_one(2)" $ \example exampleLen -> checked (c_duckdb_v2_function_docs_add_example docs (ConstPtr nullPtr) 0 example exampleLen)
  withView "numeric" $ \category categoryLen -> checked (c_duckdb_v2_function_docs_add_category docs category categoryLen)

-- | Wrap a pointer that the test owns. The engine does not destroy it.
borrowedOpaque :: Ptr Void -> DuckDBV2Opaque
borrowedOpaque ptr = DuckDBV2Opaque ptr (DuckDBV2OpaqueDestroyFn nullFunPtr) (DuckDBV2OpaqueEqualsFn nullFunPtr)

-- | Count one invocation of a callback. Callbacks can run on more than one thread.
countCall :: IORef Int -> IO ()
countCall calls = atomicModifyIORef' calls (\count -> (count + 1, ()))

-- | Add a value to the front of a list. Callbacks can run on more than one thread.
record :: IORef [a] -> a -> IO ()
record ref value = atomicModifyIORef' ref (\values -> (value : values, ()))

callbackGuard :: IORef [String] -> Ptr DuckDBV2ErrorInfoHandle -> IO () -> IO ()
callbackGuard failures err action =
  action `catch` \(failure :: SomeException) -> do
    modifyIORef' failures (show failure :)
    info <- peek err
    void (c_duckdb_v2_error_info_set_code info DuckDBV2ErrorApi)
    withView (show failure) $ \message messageLen -> void (c_duckdb_v2_error_info_set_text info message messageLen)

-- | Run a statement that must fail. Use it where the header names no code for the failure.
statementFails :: (HasCallStack) => DuckDBV2ConnectionHandle -> String -> IO ()
statementFails conn sql = statementError conn sql >>= \(code, _) -> assertBool (sql <> " fails") (code /= DuckDBV2ErrorNone)

-- | Fail a callback on purpose at a stage. 'callbackGuard' records the failure and reports it to DuckDB.
failOnPurpose :: String -> IO ()
failOnPurpose stage = throwIO (userError ("v2 deliberate " <> stage <> " failure"))

-- | Run a statement that a callback fails on purpose at a stage.
-- The statement must fail with the text of the callback, and the failure list must hold only that failure.
-- The function clears the failure list.
expectCallbackFailure :: (HasCallStack) => IORef [String] -> DuckDBV2ConnectionHandle -> String -> String -> IO ()
expectCallbackFailure failures conn sql stage = do
  (code, message) <- statementError conn sql
  let expected = show (userError ("v2 deliberate " <> stage <> " failure"))
  assertBool (sql <> " fails") (code /= DuckDBV2ErrorNone)
  assertBool ("the error has the text of the callback: " <> message) (expected `isInfixOf` message)
  atomicModifyIORef' failures (\seen -> ([], seen)) >>= (@?= [expected])

-- | Register a builder once without each required part, and then once with every part.
-- The register function receives the name of the part to leave out, or an empty name for none.
-- Each registration without a part must fail, and the last registration must succeed.
eachPartRequired :: (HasCallStack) => [String] -> (String -> IO DuckDBV2Error) -> IO ()
eachPartRequired parts register = do
  forM_ parts $ \part -> register part >>= \code -> assertBool ("a registration without the " <> part <> " fails") (code /= DuckDBV2ErrorNone)
  register "" >>= (@?= DuckDBV2ErrorNone)

testScalar :: IO ()
testScalar = do
  failures <- newIORef []
  calls <- newIORef (0 :: Int)
  let callback info _context err = callbackGuard failures err $ do
        modifyIORef' calls (+ 1)
        rows <- output (c_duckdb_v2_scalar_function_exec_get_row_count info)
        vector <- output (c_duckdb_v2_scalar_function_exec_get_result info)
        dataPtr <- output (c_duckdb_v2_vector_get_data_mutable vector)
        forM_ [0 .. fromIntegral rows - 1] $ \i -> pokeElemOff (coerce dataPtr) i (42 :: Int64)
  bracket
    (DuckDBV2ScalarFunctionExecCallbackFn <$> toFunPtr (DuckDBV2ScalarFunctionExecCallbackFn_Aux callback))
    (freeHaskellFunPtr . getField @"unwrap")
    $ \callbackPtr ->
      withConnection $ \conn -> withFactory conn $ \factory ->
        withHandle
          (c_duckdb_v2_factory_create_type_from_id factory DuckDBV2LogicalTypeIdBigInt (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0)
          c_duckdb_v2_logical_type_destroy
          $ \ty ->
            withHandle (c_duckdb_v2_scalar_function_create factory) c_duckdb_v2_scalar_function_destroy $ \function -> do
              withView "v2_answer" $ \name nameLen -> checked (c_duckdb_v2_scalar_function_set_name function name nameLen)
              signature <- output (c_duckdb_v2_scalar_function_get_signature function)
              checked (c_duckdb_v2_function_signature_set_return_type signature ty)
              checked (c_duckdb_v2_scalar_function_set_exec_callback function callbackPtr)
              checked (c_duckdb_v2_connection_register_scalar_function conn function)
              withResult conn "SELECT v2_answer() FROM range(3)" $ \result -> readIntegers result >>= (@?= replicate 3 (Just 42))
  readIORef failures >>= (@?= [])
  readIORef calls >>= assertBool "scalar callback was invoked" . (> 0)

testTable :: IO ()
testTable = do
  failures <- newIORef []
  destroyed <- newIORef (0 :: Int)
  let destroyState ptr = free ptr >> modifyIORef' destroyed (+ 1)
      bind info result context err = callbackGuard failures err $ do
        contextFactory <- output (c_duckdb_v2_context_get_factory context)
        withHandle (c_duckdb_v2_function_bind_get_arg_value info 0) c_duckdb_v2_value_destroy $ \value ->
          output (c_duckdb_v2_value_get_bigint value) >>= (@?= 3)
        withHandle
          (c_duckdb_v2_factory_create_type_from_id contextFactory DuckDBV2LogicalTypeIdBigInt (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0)
          c_duckdb_v2_logical_type_destroy
          $ \ty ->
            withView "amount" $ \name nameLen -> checked (c_duckdb_v2_table_function_bind_add_result_column result name nameLen ty)
        checked (c_duckdb_v2_table_function_bind_set_cardinality result 3 (CBool 1))
      execute info _context err = callbackGuard failures err $ do
        state <- output (c_duckdb_v2_data_source_exec_get_global_state info)
        emitted <- peek (coerce state :: Ptr Int64)
        chunk <- output (c_duckdb_v2_data_source_exec_get_output_chunk info)
        vector <- output (c_duckdb_v2_data_chunk_get_vector chunk 0)
        if emitted == 0
          then do
            raw <- output (c_duckdb_v2_vector_get_data_mutable vector)
            forM_ [0 .. 2] $ \i -> pokeElemOff (coerce raw) i (42 + fromIntegral i :: Int64)
            checked (c_duckdb_v2_vector_set_size vector 3)
            poke (coerce state) (1 :: Int64)
          else checked (c_duckdb_v2_vector_set_size vector 0)
  bracket (DuckDBV2OpaqueDestroyFn <$> toFunPtr (DuckDBV2OpaqueDestroyFn_Aux destroyState)) (freeHaskellFunPtr . getField @"unwrap") $ \destroyPtr -> do
    let initialize info _context err = callbackGuard failures err $ do
          state <- malloc
          poke state (0 :: Int64)
          with (DuckDBV2Opaque (coerce state) destroyPtr (DuckDBV2OpaqueEqualsFn nullFunPtr)) $ \opaque ->
            checked (c_duckdb_v2_data_source_init_global_set_global_state info opaque)
          checked (c_duckdb_v2_data_source_init_global_set_max_threads info 1)
    bracket
      (DuckDBV2TableFunctionBindCallbackFn <$> toFunPtr (DuckDBV2TableFunctionBindCallbackFn_Aux bind))
      (freeHaskellFunPtr . getField @"unwrap")
      $ \bindPtr ->
        bracket
          (DuckDBV2DataSourceInitGlobalCallbackFn <$> toFunPtr (DuckDBV2DataSourceInitGlobalCallbackFn_Aux initialize))
          (freeHaskellFunPtr . getField @"unwrap")
          $ \initializePtr ->
            bracket
              (DuckDBV2DataSourceExecCallbackFn <$> toFunPtr (DuckDBV2DataSourceExecCallbackFn_Aux execute))
              (freeHaskellFunPtr . getField @"unwrap")
              $ \executePtr ->
                withConnection $ \conn -> withFactory conn $ \factory -> do
                  withHandle
                    (c_duckdb_v2_factory_create_type_from_id factory DuckDBV2LogicalTypeIdBigInt (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0)
                    c_duckdb_v2_logical_type_destroy
                    $ \ty ->
                      withHandle (c_duckdb_v2_table_function_create factory) c_duckdb_v2_table_function_destroy $ \function -> do
                        withView "v2_scan" $ \name nameLen -> checked (c_duckdb_v2_table_function_set_name function name nameLen)
                        signature <- output (c_duckdb_v2_table_function_get_signature function)
                        withView "count" $ \name nameLen -> checked (c_duckdb_v2_function_signature_add_parameter signature name nameLen ty (coerce nullPtr) DuckDBV2FunctionParameterKindStandard)
                        checked (c_duckdb_v2_table_function_set_bind_callback function bindPtr)
                        useDataSource factory (c_duckdb_v2_table_function_set_data_source function) $ \source -> do
                          checked (c_duckdb_v2_data_source_set_init_global_callback source initializePtr)
                          checked (c_duckdb_v2_data_source_set_exec_callback source executePtr)
                        checked (c_duckdb_v2_connection_register_table_function conn function)
                  withResult conn "SELECT amount FROM v2_scan(3)" $ \result -> readIntegers result >>= (@?= [Just 42, Just 43, Just 44])
  readIORef failures >>= (@?= [])
  readIORef destroyed >>= (@?= 1)

testAggregate :: IO ()
testAggregate = do
  failures <- newIORef []
  combinations <- newIORef (0 :: Int)
  let stateSize info err =
        callbackGuard failures err $
          checked (c_duckdb_v2_aggregate_function_size_set_state_size info (fromIntegral (staticSizeOf (Proxy @Int64))))
      initialize info err = callbackGuard failures err $ do
        states <- output (c_duckdb_v2_aggregate_function_init_get_states info)
        count <- output (c_duckdb_v2_aggregate_function_init_get_state_count info)
        forM_ [0 .. fromIntegral count - 1] $ \i -> peekElemOff states i >>= \state -> poke (coerce state) (0 :: Int64)
      update info err = callbackGuard failures err $ do
        states <- output (c_duckdb_v2_aggregate_function_update_get_states info)
        count <- output (c_duckdb_v2_aggregate_function_update_get_row_count info)
        vector <- output (c_duckdb_v2_aggregate_function_update_get_arg info 0)
        checked (c_duckdb_v2_vector_flatten vector)
        view <- output (c_duckdb_v2_vector_get_view vector)
        forM_ [0 .. fromIntegral count - 1] $ \i -> do
          index <-
            if getField @"sel" view == coerce nullPtr
              then pure i
              else fromIntegral <$> peekElemOff (coerce (getField @"sel" view) :: Ptr DuckDBV2SelT) i
          value <- peekElemOff (coerce (getField @"data'" view)) index
          state <- coerce <$> peekElemOff states i
          total <- peek state
          poke state (total + value :: Int64)
      combine info err = callbackGuard failures err $ do
        modifyIORef' combinations (+ 1)
        sources <- output (c_duckdb_v2_aggregate_function_combine_get_sources info)
        targets <- output (c_duckdb_v2_aggregate_function_combine_get_targets info)
        count <- output (c_duckdb_v2_aggregate_function_combine_get_state_count info)
        forM_ [0 .. fromIntegral count - 1] $ \i -> do
          source <- peekElemOff sources i >>= peek . coerce
          target <- coerce <$> peekElemOff targets i
          total <- peek target
          poke target (total + source :: Int64)
      finalize info err = callbackGuard failures err $ do
        states <- output (c_duckdb_v2_aggregate_function_finalize_get_states info)
        count <- output (c_duckdb_v2_aggregate_function_finalize_get_state_count info)
        offset <- output (c_duckdb_v2_aggregate_function_finalize_get_result_offset info)
        vector <- output (c_duckdb_v2_aggregate_function_finalize_get_result info)
        raw <- output (c_duckdb_v2_vector_get_data_mutable vector)
        forM_ [0 .. fromIntegral count - 1] $ \i -> do
          total <- peekElemOff states i >>= peek . coerce
          pokeElemOff (coerce raw) (fromIntegral offset + i) (total :: Int64)
  bracket
    (DuckDBV2AggregateFunctionSizeCallbackFn <$> toFunPtr (DuckDBV2AggregateFunctionSizeCallbackFn_Aux stateSize))
    (freeHaskellFunPtr . getField @"unwrap")
    $ \sizePtr ->
      bracket
        (DuckDBV2AggregateFunctionInitCallbackFn <$> toFunPtr (DuckDBV2AggregateFunctionInitCallbackFn_Aux initialize))
        (freeHaskellFunPtr . getField @"unwrap")
        $ \initializePtr ->
          bracket
            (DuckDBV2AggregateFunctionUpdateCallbackFn <$> toFunPtr (DuckDBV2AggregateFunctionUpdateCallbackFn_Aux update))
            (freeHaskellFunPtr . getField @"unwrap")
            $ \updatePtr ->
              bracket
                (DuckDBV2AggregateFunctionCombineCallbackFn <$> toFunPtr (DuckDBV2AggregateFunctionCombineCallbackFn_Aux combine))
                (freeHaskellFunPtr . getField @"unwrap")
                $ \combinePtr ->
                  bracket
                    (DuckDBV2AggregateFunctionFinalizeCallbackFn <$> toFunPtr (DuckDBV2AggregateFunctionFinalizeCallbackFn_Aux finalize))
                    (freeHaskellFunPtr . getField @"unwrap")
                    $ \finalizePtr ->
                      withConnection $ \conn -> withFactory conn $ \factory -> do
                        withHandle
                          (c_duckdb_v2_factory_create_type_from_id factory DuckDBV2LogicalTypeIdBigInt (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0)
                          c_duckdb_v2_logical_type_destroy
                          $ \ty ->
                            withHandle (c_duckdb_v2_aggregate_function_create factory) c_duckdb_v2_aggregate_function_destroy $ \function -> do
                              withView "v2_sum" $ \name nameLen -> checked (c_duckdb_v2_aggregate_function_set_name function name nameLen)
                              signature <- output (c_duckdb_v2_aggregate_function_get_signature function)
                              withView "value" $ \name nameLen -> checked (c_duckdb_v2_function_signature_add_parameter signature name nameLen ty (coerce nullPtr) DuckDBV2FunctionParameterKindStandard)
                              checked (c_duckdb_v2_function_signature_set_return_type signature ty)
                              checked (c_duckdb_v2_aggregate_function_set_size_callback function sizePtr)
                              checked (c_duckdb_v2_aggregate_function_set_init_callback function initializePtr)
                              checked (c_duckdb_v2_aggregate_function_set_update_callback function updatePtr)
                              checked (c_duckdb_v2_aggregate_function_set_combine_callback function combinePtr)
                              checked (c_duckdb_v2_aggregate_function_set_finalize_callback function finalizePtr)
                              checked (c_duckdb_v2_connection_register_aggregate_function conn function)
                        withResult conn "SELECT v2_sum(i::BIGINT) FROM range(12) t(i) GROUP BY i % 3 ORDER BY i % 3" $ \result ->
                          readIntegers result >>= (@?= [Just 18, Just 22, Just 26])
                        withResult conn "SELECT v2_sum(i::BIGINT) OVER () FROM range(4096) t(i) LIMIT 1" $ \result ->
                          readIntegers result >>= (@?= [Just 8386560])
  readIORef failures >>= (@?= [])
  readIORef combinations >>= assertBool "window execution combines aggregate states" . (> 0)

-- | Give a cast builder a scalar function with one standard parameter and an explicit result type. The cast copies
-- the scalar definition when it takes it, so queries run after the scalar builder has been destroyed.
withCastScalar
  :: DuckDBV2FactoryHandle
  -> DuckDBV2LogicalTypeHandle
  -> DuckDBV2LogicalTypeHandle
  -> DuckDBV2ScalarFunctionExecCallbackFn
  -> (DuckDBV2ScalarFunctionHandle -> IO a)
  -> IO a
withCastScalar factory source target execute action =
  withHandle (c_duckdb_v2_scalar_function_create factory) c_duckdb_v2_scalar_function_destroy $ \scalar -> do
    withView "v2_cast" $ \name nameLen -> checked (c_duckdb_v2_scalar_function_set_name scalar name nameLen)
    signature <- output (c_duckdb_v2_scalar_function_get_signature scalar)
    withView "value" $ \name nameLen ->
      checked (c_duckdb_v2_function_signature_add_parameter signature name nameLen source (coerce nullPtr) DuckDBV2FunctionParameterKindStandard)
    checked (c_duckdb_v2_function_signature_set_return_type signature target)
    checked (c_duckdb_v2_scalar_function_set_exec_callback scalar execute)
    action scalar

testCast :: IO ()
testCast = do
  failures <- newIORef []
  let execute offset info context err = callbackGuard failures err $ do
        assertBool "cast context is borrowed and non-null" (context /= coerce nullPtr)
        count <- output (c_duckdb_v2_scalar_function_exec_get_row_count info)
        values <- output (c_duckdb_v2_scalar_function_exec_get_arg info 0) >>= readArgument count
        result <- output (c_duckdb_v2_scalar_function_exec_get_result info)
        raw <- output (c_duckdb_v2_vector_get_data_mutable result)
        forM_ (zip [0 ..] values) $ \(i, value) -> pokeElemOff (coerce raw) i (value + offset)
      withExecute offset =
        bracket
          (DuckDBV2ScalarFunctionExecCallbackFn <$> toFunPtr (DuckDBV2ScalarFunctionExecCallbackFn_Aux (execute offset)))
          (freeHaskellFunPtr . getField @"unwrap")
  withExecute 100 $ \cast -> withExecute 200 $ \tryCast ->
    withConnection $ \conn -> withFactory conn $ \factory -> withType factory "BIGINT" $ \ty -> withView "v2_shifted" $ \name nameLen -> do
      withHandle (c_duckdb_v2_custom_type_create factory) c_duckdb_v2_custom_type_destroy $ \custom -> do
        checked (c_duckdb_v2_custom_type_set_name custom name nameLen)
        checked (c_duckdb_v2_custom_type_set_base_type custom ty)
        checked (c_duckdb_v2_connection_register_custom_type conn custom)
      withHandle (c_duckdb_v2_factory_create_type_with_alias factory ty name nameLen) c_duckdb_v2_logical_type_destroy $ \alias ->
        withHandle (c_duckdb_v2_cast_function_create factory) c_duckdb_v2_cast_function_destroy $ \function -> do
          checked (c_duckdb_v2_cast_function_set_source_type function ty)
          checked (c_duckdb_v2_cast_function_set_target_type function alias)
          withCastScalar factory ty alias cast $ \scalar -> checked (c_duckdb_v2_cast_function_set_function function scalar)
          withCastScalar factory ty alias tryCast $ \scalar -> checked (c_duckdb_v2_cast_function_set_try_function function scalar)
          checked (c_duckdb_v2_connection_register_cast_function conn function)
      withResult conn "SELECT CAST(i::BIGINT AS v2_shifted)::BIGINT FROM range(3) t(i)" $ \result -> readIntegers result >>= (@?= [Just 100, Just 101, Just 102])
      withResult conn "SELECT TRY_CAST(i::BIGINT AS v2_shifted)::BIGINT FROM range(3) t(i)" $ \result -> readIntegers result >>= (@?= [Just 200, Just 201, Just 202])
  readIORef failures >>= (@?= [])

testVectorMutation :: IO ()
testVectorMutation = withConnection $ \conn -> withFactory conn $ \factory ->
  withHandle
    (c_duckdb_v2_factory_create_type_from_id factory DuckDBV2LogicalTypeIdBigInt (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0)
    c_duckdb_v2_logical_type_destroy
    $ \integer ->
      withHandle
        (c_duckdb_v2_factory_create_type_from_id factory DuckDBV2LogicalTypeIdVarchar (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0)
        c_duckdb_v2_logical_type_destroy
        $ \text ->
          withArray [integer, text] $ \types ->
            withHandle (c_duckdb_v2_data_chunk_create factory (ConstPtr types) 2) c_duckdb_v2_data_chunk_destroy $ \chunk -> do
              vector <- output (c_duckdb_v2_data_chunk_get_vector chunk 0)
              withHandle (c_duckdb_v2_value_create_bigint factory 7) c_duckdb_v2_value_destroy $ \value ->
                checked (c_duckdb_v2_vector_make_constant vector value 4)
              constant <- output (c_duckdb_v2_vector_get_view vector)
              getField @"count" constant @?= 4
              forM_ [0 .. 3] $ \i -> peekElemOff (coerce (getField @"sel" constant) :: Ptr DuckDBV2SelT) i >>= (@?= 0)
              peek (coerce (getField @"data'" constant)) >>= (@?= (7 :: Int64))
              checked (c_duckdb_v2_vector_make_sequence vector 10 3 4)
              alloca $ \view -> do
                c_duckdb_v2_vector_get_view vector view nullPtr >>= (@?= DuckDBV2ErrorInputInvalid)
                invalid <- peek view
                getField @"data'" invalid @?= coerce nullPtr
                getField @"count" invalid @?= 0
              checked (c_duckdb_v2_vector_flatten vector)
              flat <- output (c_duckdb_v2_vector_get_view vector)
              forM [0 .. 3] (peekElemOff (coerce (getField @"data'" flat))) >>= (@?= ([10, 13, 16, 19] :: [Int64]))
              checked (c_duckdb_v2_vector_set_null vector 1)
              validity <- output (c_duckdb_v2_vector_flat_get_validity_mutable vector)
              peek validity >>= \word -> assertBool "only the chosen row is null" (testBit word 0 && not (testBit word 1) && testBit word 2)
              checked (c_duckdb_v2_vector_set_size vector 2)
              strings <- output (c_duckdb_v2_data_chunk_get_vector chunk 1)
              let values = ["", "a\0b", replicate 12 'x', replicate 13 'y', replicate 100 'z']
              checked (c_duckdb_v2_vector_set_size strings (fromIntegral (length values)))
              forM_ (zip [0 ..] values) $ \(i, value) -> withView value $ \input inputLen ->
                withHandle (c_duckdb_v2_value_create_varchar factory input inputLen) c_duckdb_v2_value_destroy $ \owned ->
                  checked (c_duckdb_v2_vector_set_value strings i owned)
              stringView <- output (c_duckdb_v2_vector_get_view strings)
              forM
                (zip [0 ..] values)
                ( \(i, value) -> do
                    storage <- peekElemOff (coerce (getField @"data'" stringView) :: Ptr DuckDBV2Bytes) i
                    let payload = getField @"value" storage
                        len = getField @"length" (getField @"inlined" payload)
                    len @?= fromIntegral (length value)
                    with storage $ \ptr -> do
                      let bytes =
                            if len <= fromIntegral dUCKDB_V2_BYTES_INLINE_LENGTH
                              then coerce (getField @"inlined" (getField @"inlined" (getField @"value" ptr)))
                              else getField @"ptr" (getField @"pointer" payload)
                      peekCStringLen (bytes, fromIntegral len)
                )
                >>= (@?= values)
              arena <- output (c_duckdb_v2_vector_get_arena strings)
              allocated <- output (c_duckdb_v2_arena_allocate arena 100)
              fillBytes allocated 120 100
              peekCStringLen (coerce allocated, 100) >>= (@?= replicate 100 'x')

testOptions :: IO ()
testOptions =
  withHandle c_duckdb_v2_environment_create c_duckdb_v2_environment_destroy $ \env ->
    withHandle (c_duckdb_v2_instance_create env) c_duckdb_v2_instance_destroy $ \instanceHandle -> do
      config <- output (c_duckdb_v2_instance_get_config instanceHandle)
      withView "threads" $ \name nameLen -> withView "2" $ \setting settingLen ->
        checked (c_duckdb_v2_config_set_option_text config name nameLen setting settingLen DuckDBV2SettingScopeDefault)
      withView ":memory:" $ \path pathLen -> checked (c_duckdb_v2_instance_attach instanceHandle (coerce nullPtr) 0 path pathLen (coerce nullPtr) (CBool 1))
      withHandle (c_duckdb_v2_connection_create instanceHandle) c_duckdb_v2_connection_destroy $ \first ->
        withHandle (c_duckdb_v2_connection_create instanceHandle) c_duckdb_v2_connection_destroy $ \second -> do
          firstConfig <- output (c_duckdb_v2_connection_get_config first)
          secondConfig <- output (c_duckdb_v2_connection_get_config second)
          withView "TimeZone" $ \name nameLen -> do
            withView "Europe/Berlin" $ \setting settingLen -> checked (c_duckdb_v2_config_set_option_text firstConfig name nameLen setting settingLen DuckDBV2SettingScopeGlobal)
            withView "UTC" $ \setting settingLen -> checked (c_duckdb_v2_config_set_option_text firstConfig name nameLen setting settingLen DuckDBV2SettingScopeSession)
            alloca $ \scope -> do
              withHandle (\value -> c_duckdb_v2_config_get_option_value firstConfig name nameLen value scope) c_duckdb_v2_value_destroy $ \value ->
                outputView (c_duckdb_v2_value_get_varchar value) >>= (@?= "UTC")
              peek scope >>= (@?= DuckDBV2SettingScopeSession)
            alloca $ \scope -> do
              withHandle (\value -> c_duckdb_v2_config_get_option_value secondConfig name nameLen value scope) c_duckdb_v2_value_destroy $ \value ->
                outputView (c_duckdb_v2_value_get_varchar value) >>= (@?= "Europe/Berlin")
              peek scope >>= (@?= DuckDBV2SettingScopeGlobal)
            withResult first "SELECT EXTRACT(hour FROM TIMESTAMPTZ '2000-01-01 00:00:00+00')::BIGINT" $ \result -> readIntegers result >>= (@?= [Just 0])
            withResult second "SELECT EXTRACT(hour FROM TIMESTAMPTZ '2000-01-01 00:00:00+00')::BIGINT" $ \result -> readIntegers result >>= (@?= [Just 1])

testCopy :: IO ()
testCopy = do
  (path, handle) <- openBinaryTempFile "." "duckdb-v2-copy"
  hClose handle
  withCString path $ \name -> removeTestFile name >>= (@?= 0)
  failures <- newIORef []
  destroyed <- newIORef (0 :: Int, 0 :: Int, 0 :: Int)
  prepared <- newIORef (0 :: Int)
  flushed <- newIORef (0 :: Int64)
  finalized <- newIORef (0 :: Int)
  let destroyState ptr = do
        marker <- peek (coerce ptr :: Ptr Int64)
        atomicModifyIORef' destroyed $ \(bound, initialized, batches) ->
          ( if marker == -1
              then (bound + 1, initialized, batches)
              else if marker == -2 then (bound, initialized + 1, batches) else (bound, initialized, batches + 1)
          , ()
          )
        free ptr
  bracket (DuckDBV2OpaqueDestroyFn <$> toFunPtr (DuckDBV2OpaqueDestroyFn_Aux destroyState)) (freeHaskellFunPtr . getField @"unwrap") $ \destroyPtr -> do
    let setState setter marker = do
          state <- malloc
          poke state (marker :: Int64)
          with (DuckDBV2Opaque (coerce state) destroyPtr (DuckDBV2OpaqueEqualsFn nullFunPtr)) $ \opaque -> checked (setter opaque)
        bind info _context err = callbackGuard failures err $ do
          output (c_duckdb_v2_copy_to_bind_get_column_count info) >>= (@?= 1)
          withHandle (c_duckdb_v2_copy_to_bind_get_column_type info 0) c_duckdb_v2_logical_type_destroy $ \ty ->
            output (c_duckdb_v2_logical_type_get_id ty) >>= (@?= DuckDBV2LogicalTypeIdBigInt)
          setState (c_duckdb_v2_copy_to_bind_set_bind_data info) (-1)
        initialize info _context err = callbackGuard failures err $ do
          bound <- output (c_duckdb_v2_copy_to_init_get_bind_data info)
          peek (coerce bound) >>= (@?= (-1 :: Int64))
          setState (c_duckdb_v2_copy_to_init_set_init_data info) (-2)
        batch info _context err = callbackGuard failures err $
          withHandle (c_duckdb_v2_copy_to_batch_take_input info) c_duckdb_v2_column_data_collection_destroy $ \input -> do
            atomicModifyIORef' prepared $ \count -> (count + 1, ())
            count <- output (c_duckdb_v2_column_data_collection_row_count input)
            alloca $ \second -> do
              poke second (coerce nullPtr)
              c_duckdb_v2_copy_to_batch_take_input info second (coerce nullPtr) >>= (@?= DuckDBV2ErrorInputInvalid)
              peek second >>= (@?= coerce nullPtr)
            setState (c_duckdb_v2_copy_to_batch_set_batch_data info) (fromIntegral count)
        flush info _context err = callbackGuard failures err $ do
          initialized <- output (c_duckdb_v2_copy_to_flush_get_init_data info)
          peek (coerce initialized) >>= (@?= (-2 :: Int64))
          state <- output (c_duckdb_v2_copy_to_flush_get_batch_data info)
          count <- peek (coerce state)
          atomicModifyIORef' flushed $ \total -> (total + count, ())
        finalize info _context err = callbackGuard failures err $ do
          initialized <- output (c_duckdb_v2_copy_to_finalize_get_init_data info)
          peek (coerce initialized) >>= (@?= (-2 :: Int64))
          readIORef flushed >>= (@?= 5)
          modifyIORef' finalized (+ 1)
    bracket (DuckDBV2CopyToBindCallbackFn <$> toFunPtr (DuckDBV2CopyToBindCallbackFn_Aux bind)) (freeHaskellFunPtr . getField @"unwrap") $ \bindPtr ->
      bracket (DuckDBV2CopyToInitCallbackFn <$> toFunPtr (DuckDBV2CopyToInitCallbackFn_Aux initialize)) (freeHaskellFunPtr . getField @"unwrap") $ \initializePtr ->
        bracket (DuckDBV2CopyToBatchCallbackFn <$> toFunPtr (DuckDBV2CopyToBatchCallbackFn_Aux batch)) (freeHaskellFunPtr . getField @"unwrap") $ \batchPtr ->
          bracket (DuckDBV2CopyToFlushCallbackFn <$> toFunPtr (DuckDBV2CopyToFlushCallbackFn_Aux flush)) (freeHaskellFunPtr . getField @"unwrap") $ \flushPtr ->
            bracket
              (DuckDBV2CopyToFinalizeCallbackFn <$> toFunPtr (DuckDBV2CopyToFinalizeCallbackFn_Aux finalize))
              (freeHaskellFunPtr . getField @"unwrap")
              $ \finalizePtr ->
                withConnection $ \conn -> withFactory conn $ \factory -> do
                  withHandle (c_duckdb_v2_copy_function_create factory) c_duckdb_v2_copy_function_destroy $ \function -> do
                    withView "v2_count" $ \name nameLen -> checked (c_duckdb_v2_copy_function_set_name function name nameLen)
                    checked (c_duckdb_v2_copy_to_set_bind_callback function bindPtr)
                    checked (c_duckdb_v2_copy_to_set_init_callback function initializePtr)
                    checked (c_duckdb_v2_copy_to_set_batch_callback function batchPtr)
                    checked (c_duckdb_v2_copy_to_set_flush_callback function flushPtr)
                    checked (c_duckdb_v2_copy_to_set_finalize_callback function finalizePtr)
                    checked (c_duckdb_v2_connection_register_copy_function conn function)
                  withResult conn ("COPY (SELECT i::BIGINT FROM range(5) t(i)) TO '" <> path <> "' (FORMAT v2_count, USE_TMP_FILE FALSE)") $ \result ->
                    readIntegers result >>= (@?= [Just 5])
  readIORef failures >>= (@?= [])
  batches <- readIORef prepared
  assertBool "COPY prepared a batch" (batches > 0)
  readIORef destroyed >>= (@?= (1, 1, batches))
  readIORef finalized >>= (@?= 1)

-- | Remove the temporary file through the C standard library.
foreign import ccall unsafe "remove"
  removeTestFile :: CString -> IO CInt

testFileSystem :: IO ()
testFileSystem =
  bracket
    ( do
        (path, handle) <- openBinaryTempFile "." "duckdb-v2-file"
        hClose handle
        pure path
    )
    (\path -> withCString path $ \name -> removeTestFile name >>= (@?= 0))
    ( \path -> withConnection $ \conn -> do
        fileSystem <- output (c_duckdb_v2_connection_get_file_system conn)
        withArrayLen [DuckDBV2FileFlagRead, DuckDBV2FileFlagWrite] $ \flagCount flags ->
          withView path $ \name nameLen -> do
            let openFile = c_duckdb_v2_file_system_open fileSystem name nameLen (ConstPtr flags) (fromIntegral flagCount) (coerce nullPtr)
            withHandle openFile c_duckdb_v2_file_destroy $ \file ->
              withCStringLen "alpha\0omega" $ \(bytes, len) -> allocaBytes (len + 1) $ \buffer -> do
                output (c_duckdb_v2_file_write_at file (coerce bytes) (fromIntegral len) 0) >>= (@?= fromIntegral len)
                output (c_duckdb_v2_file_tell file) >>= (@?= 0)
                output (c_duckdb_v2_file_size file) >>= (@?= fromIntegral len)
                output (c_duckdb_v2_file_read_at file buffer (fromIntegral len) 0) >>= (@?= fromIntegral len)
                peekCStringLen (coerce buffer, len) >>= (@?= "alpha\0omega")
                output (c_duckdb_v2_file_tell file) >>= (@?= 0)
                output (c_duckdb_v2_file_read file buffer (fromIntegral len)) >>= (@?= fromIntegral len)
                withCString "!" $ \suffix -> output (c_duckdb_v2_file_write file (coerce suffix) 1) >>= (@?= 1)
                output (c_duckdb_v2_file_tell file) >>= (@?= fromIntegral (len + 1))
                checked (c_duckdb_v2_file_sync file)
                checked (c_duckdb_v2_file_seek file 0)
                output (c_duckdb_v2_file_read file buffer (fromIntegral (len + 1))) >>= (@?= fromIntegral (len + 1))
                peekCStringLen (coerce buffer, len + 1) >>= (@?= "alpha\0omega!")
                output (c_duckdb_v2_file_read file buffer 1) >>= (@?= 0)
                checked (c_duckdb_v2_file_close file)
    )

testLogging :: IO ()
testLogging = do
  failures <- newIORef []
  let execute info context err = callbackGuard failures err $ do
        withView "" $ \logType logTypeLen -> withView "v2 callback message" $ \message messageLen ->
          checked (c_duckdb_v2_context_log context DuckDBV2LogLevelInfo logType logTypeLen message messageLen)
        vector <- output (c_duckdb_v2_scalar_function_exec_get_result info)
        raw <- output (c_duckdb_v2_vector_get_data_mutable vector)
        poke (coerce raw) (1 :: Int64)
  bracket
    (DuckDBV2ScalarFunctionExecCallbackFn <$> toFunPtr (DuckDBV2ScalarFunctionExecCallbackFn_Aux execute))
    (freeHaskellFunPtr . getField @"unwrap")
    $ \executePtr ->
      withConnection $ \conn -> withFactory conn $ \factory -> do
        withHandle
          (c_duckdb_v2_factory_create_type_from_id factory DuckDBV2LogicalTypeIdBigInt (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0)
          c_duckdb_v2_logical_type_destroy
          $ \ty ->
            withHandle (c_duckdb_v2_scalar_function_create factory) c_duckdb_v2_scalar_function_destroy $ \function -> do
              withView "v2_log" $ \name nameLen -> checked (c_duckdb_v2_scalar_function_set_name function name nameLen)
              signature <- output (c_duckdb_v2_scalar_function_get_signature function)
              checked (c_duckdb_v2_function_signature_set_return_type signature ty)
              checked (c_duckdb_v2_scalar_function_set_exec_callback function executePtr)
              checked (c_duckdb_v2_connection_register_scalar_function conn function)
        withResult conn "CALL enable_logging()" consume
        withResult conn "SET logging_level='info'" consume
        withResult conn "SELECT v2_log()" $ \result -> readIntegers result >>= (@?= [Just 1])
        withResult conn "SELECT count(*)::BIGINT FROM duckdb_logs WHERE message='v2 callback message'" $ \result -> readIntegers result >>= (@?= [Just 1])
        withResult conn "CALL disable_logging()" consume
        withResult conn "SELECT v2_log()" $ \result -> readIntegers result >>= (@?= [Just 1])
        withResult conn "SELECT count(*)::BIGINT FROM duckdb_logs WHERE message='v2 callback message'" $ \result -> readIntegers result >>= (@?= [Just 1])
  readIORef failures >>= (@?= [])

testTextSink :: IO ()
testTextSink = do
  received <- newIORef []
  failures <- newIORef []
  let callback text len _user err = callbackGuard failures err $ do
        rendered <- readView (text, len)
        modifyIORef' received (rendered :)
  bracket (DuckDBV2TextSinkFn <$> toFunPtr (DuckDBV2TextSinkFn_Aux callback)) (freeHaskellFunPtr . getField @"unwrap") $ \sink -> withConnection $ \conn ->
    withStatement conn "SELECT 42::BIGINT AS answer" $ \statement -> alloca $ \result -> do
      poke result (coerce nullPtr)
      checked (c_duckdb_v2_statement_execute conn statement (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0 result)
      original <- peek result
      assertBool "execution returns a live result" (original /= coerce nullPtr)
      flip finally (c_duckdb_v2_result_destroy result >>= (@?= DuckDBV2ErrorNone)) $
        withView "" $ \nullText nullTextLen -> do
          alloca $ \err -> do
            poke err (coerce nullPtr)
            flip finally (c_duckdb_v2_error_info_destroy err >>= (@?= DuckDBV2ErrorNone)) $ do
              code <- c_duckdb_v2_result_render_box result 0 80 20 nullText nullTextLen 2 0 sink (coerce nullPtr) err
              code @?= DuckDBV2ErrorInputInvalid
              peek result >>= (@?= original)
              readIORef received >>= (@?= [])
          checked (c_duckdb_v2_result_render_box result 0 80 20 nullText nullTextLen 0 0 sink (coerce nullPtr))
          peek result >>= (@?= coerce nullPtr)
  readIORef failures >>= (@?= [])
  rendered <- readIORef received
  length rendered @?= 1
  assertBool "rendered box contains its column and value" (all (\text -> "answer" `isInfixOf` text && "42" `isInfixOf` text) rendered)

testArrow :: IO ()
testArrow = withConnection $ \conn -> withStatement conn "SELECT i::BIGINT AS amount FROM range(5) t(i)" $ \statement -> alloca $ \result -> alloca $ \streamPtr -> do
  poke result (coerce nullPtr)
  checked (c_duckdb_v2_statement_execute_arrow conn statement (coerce nullPtr) (coerce nullPtr) (coerce nullPtr) 0 0 result)
  fillBytes streamPtr 0 (staticSizeOf (Proxy @ArrowArrayStream))
  checked (c_duckdb_v2_arrow_result_to_arrow_c_stream result streamPtr)
  peek result >>= (@?= coerce nullPtr)
  stream <- peek streamPtr
  assertBool "Arrow stream owns a release callback" (getField @"release" stream /= nullFunPtr)
  flip finally (fromFunPtr (getField @"release" stream) streamPtr) $ do
    alloca $ \schemaPtr -> do
      fillBytes schemaPtr 0 (staticSizeOf (Proxy @ArrowSchema))
      fromFunPtr (getField @"get_schema" stream) streamPtr schemaPtr >>= (@?= 0)
      schema <- peek schemaPtr
      getField @"n_children" schema @?= 1
      fromFunPtr (getField @"release" schema) schemaPtr
    let fetch total = alloca $ \arrayPtr -> do
          fillBytes arrayPtr 0 (staticSizeOf (Proxy @ArrowArray))
          fromFunPtr (getField @"get_next" stream) streamPtr arrayPtr >>= (@?= 0)
          array <- peek arrayPtr
          if getField @"release" array == nullFunPtr
            then pure total
            else do
              let count = getField @"length" array
              fromFunPtr (getField @"release" array) arrayPtr
              fetch (total + count)
    fetch 0 >>= (@?= 5)
