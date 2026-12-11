{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      : Database.DuckDB.Simple.ObjectCache
-- Description : Keep Haskell values in the object cache of a DuckDB instance.
--
-- Each DuckDB instance has an object cache. Extensions keep data in it that
-- costs time to make, for example the parsed metadata of a file. This module
-- keeps Haskell values in that cache, by key. Each Haskell type has its own
-- keys. A value stays in the cache until 'deleteCachedObject' removes it or the
-- instance closes. DuckDB does not evict it.
module Database.DuckDB.Simple.ObjectCache (
  cachedObject,
  contextCachedObject,
  deleteCachedObject,
) where

import Control.Exception (bracket, mask_, onException)
import Data.Dynamic (Dynamic, fromDynamic, toDyn)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Typeable (Typeable, typeRep, typeRepFingerprint)
import Database.DuckDB.Simple.Callback (callbackStateDestructor, runCallback)
import Database.DuckDB.Simple.Internal (Instance, withInstanceHandle)
import Database.DuckDB.Simple.Native
import Foreign.Ptr (castPtr, freeHaskellFunPtr, nullFunPtr, nullPtr)
import Foreign.StablePtr (castPtrToStablePtr, castStablePtrToPtr, deRefStablePtr, freeStablePtr, newStablePtr)
import Foreign.Storable (poke)
import HsBindgen.Runtime.Support.FunPtr (toFunPtr)

-- | Give the cached value of a key in the object cache of an instance. When
-- the cache has no value of the type under the key, run the action, cache its
-- value, and give it. Two threads that ask for the same key at the same time
-- run the action one time: the other thread waits and gets the same value. When
-- the action raises an exception, the cache keeps no value, and the exception
-- is an t'SQLError'. The action must avoid using the same instance's object
-- cache. Calls for the same key wait for the action to finish.
cachedObject :: forall a. (Typeable a) => Instance -> Text -> IO a -> IO a
cachedObject inst key create = withInstanceHandle inst \handle -> do
  cache <- output (c_duckdb_v2_instance_get_object_cache handle)
  getOrCreate cache key create

-- | 'cachedObject' with the object cache of the instance of a callback context.
-- Use it inside a callback. The context is borrowed for the time of the call.
-- The creation action must avoid using the same instance's object cache.
contextCachedObject :: forall a. (Typeable a) => DuckDBV2ContextHandle -> Text -> IO a -> IO a
contextCachedObject context key create = do
  cache <- output (c_duckdb_v2_context_get_object_cache context)
  getOrCreate cache key create

-- | Remove the cached value of a type under a key. A key with no value is not
-- an error.
deleteCachedObject :: forall a. (Typeable a) => Proxy a -> Instance -> Text -> IO ()
deleteCachedObject proxy inst key = withInstanceHandle inst \handle -> do
  cache <- output (c_duckdb_v2_instance_get_object_cache handle)
  withText (cacheType proxy) \kind kindLength -> withText key \name nameLength ->
    checked (c_duckdb_v2_object_cache_delete cache kind kindLength name nameLength)

-- | Look up an entry, or create it with the action. The entry holds a stable
-- pointer to a 'Dynamic' value. The destructor of the entry frees the pointer.
getOrCreate :: forall a. (Typeable a) => DuckDBV2ObjectCacheHandle -> Text -> IO a -> IO a
getOrCreate cache key create = do
  let make _ slot size err = runCallback err $ mask_ do
        value <- create
        stable <- newStablePtr (toDyn value)
        poke slot (DuckDBV2Opaque (castPtr (castStablePtrToPtr stable)) callbackStateDestructor (DuckDBV2OpaqueEqualsFn nullFunPtr))
          `onException` freeStablePtr stable
        poke size 0
  bracket (toFunPtr (DuckDBV2ObjectCacheCreateCallbackFn_Aux make)) freeHaskellFunPtr \callback ->
    withText (cacheType (Proxy @a)) \kind kindLength -> withText key \name nameLength ->
      bracket
        (output (c_duckdb_v2_object_cache_get_or_create cache kind kindLength name nameLength (DuckDBV2ObjectCacheCreateCallbackFn callback) nullPtr))
        (destroy c_duckdb_v2_object_cache_entry_destroy)
        \entry -> do
          pointer <- output (c_duckdb_v2_object_cache_entry_get_data entry)
          stored <- deRefStablePtr (castPtrToStablePtr (castPtr pointer)) :: IO Dynamic
          maybe (throwInternalError "the cached value has another type") pure (fromDynamic stored)

-- | The entry type of a Haskell type in the object cache.
cacheType :: forall a. (Typeable a) => Proxy a -> Text
cacheType proxy = "duckdb-simple:" <> Text.pack (show (typeRepFingerprint (typeRep proxy)))
