{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Database.DuckDB.Simple.Secret
-- Description : Create, read, and define DuckDB secrets.
--
-- A secret holds credentials, for example the keys of a cloud storage account.
-- DuckDB keeps secrets in its secret manager and gives them to the functions
-- that read a file. SQL has @CREATE SECRET@, @DROP SECRET@, and
-- @duckdb_secrets()@. This module creates and reads secrets from Haskell, and
-- defines a secret type whose @CREATE SECRET@ runs a Haskell function.
module Database.DuckDB.Simple.Secret (
  Secret (..),
  secret,
  SecretConflict (..),
  createSecret,
  getSecret,
  lookupSecret,
  SecretType (..),
  registerSecretType,
  registerSecretTypeOn,
) where

import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as Text
import Database.DuckDB.Simple.Callback (
  RegistrationTarget (..),
  attachOpaque,
  install,
  installAll,
  runCallback,
  targetCastFactory,
  withCallbackResources,
  withTarget,
 )
import Database.DuckDB.Simple.FromField (FieldValue)
import Database.DuckDB.Simple.Internal (Connection, connectionInstance, instanceCastFactory, withConnectionHandle)
import Database.DuckDB.Simple.LogicalRep (TypeDeclaration)
import Database.DuckDB.Simple.Materialize (ReadFactory (..), callbackReadFactory, materializeValue)
import Database.DuckDB.Simple.Native
import Database.DuckDB.Simple.ToField (fieldValueDuckValue)
import Database.DuckDB.Simple.V2.Registration (withTypeDeclaration)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (peek)

-- | A secret. An empty property is not set: DuckDB then uses its default, for
-- example the default provider of the type and the default storage.
-- 'secretValues' are the keys of the secret and their values. For a secret to
-- create, they are the options of @CREATE SECRET@. 'secretRedactedKeys' names
-- the keys whose values @duckdb_secrets()@ hides.
data Secret = Secret
  { secretType :: Text
  , secretProvider :: Text
  , secretName :: Text
  , secretStorage :: Text
  , secretPersistType :: Text
  -- ^ @temporary@, @persistent@, @transaction@, or @default@.
  , secretScope :: [Text]
  -- ^ The path prefixes that the secret applies to. No scope applies to each path.
  , secretValues :: [(Text, FieldValue)]
  , secretRedactedKeys :: [Text]
  }
  deriving (Eq, Show)

-- | A secret of a type, with no other property, scope, or key.
secret :: Text -> Secret
secret kind = Secret kind "" "" "" "" [] [] []

-- | What 'createSecret' does when a secret with the same name exists.
data SecretConflict
  = -- | Raise an error.
    SecretConflictError
  | -- | Keep the existing secret.
    SecretConflictIgnore
  | -- | Replace the existing secret.
    SecretConflictReplace
  deriving (Eq, Show, Read, Enum, Bounded)

-- | Create a secret as the equivalent @CREATE SECRET@ statement does, and copy
-- the secret that then exists. The secret function of the type and provider
-- builds the stored secret from 'secretValues'. DuckDB ignores
-- 'secretRedactedKeys' of the argument: the provider decides which keys are
-- redacted. A disabled @enable_external_access@ raises t'SQLError'.
createSecret :: Connection -> SecretConflict -> Secret -> IO Secret
createSecret conn conflict description = withConnectionHandle conn \native -> withConnectionFactory native \factory -> do
  casts <- instanceCastFactory (connectionInstance conn)
  bracket (output (c_duckdb_v2_secret_create factory)) (destroy c_duckdb_v2_secret_destroy) \handle -> do
    writeSecret factory handle description
    bracket
      (output (c_duckdb_v2_connection_create_secret native handle (conflictToNative conflict)))
      (destroy c_duckdb_v2_secret_destroy)
      (readSecret (InstanceFactory casts))

-- | Copy the secret with a name, from any storage. 'Nothing' means that no
-- secret has the name.
getSecret :: Connection -> Text -> IO (Maybe Secret)
getSecret conn name = withConnectionHandle conn \native -> do
  casts <- instanceCastFactory (connectionInstance conn)
  withText name \text textLength ->
    copyOptionalSecret (InstanceFactory casts) (output (c_duckdb_v2_connection_get_secret_by_name native text textLength))

-- | Find the secret of a type that applies best to a path, as DuckDB does for
-- the credentials of a file that it opens: the secret whose scope is the
-- longest prefix of the path. The number is the score of the match. A higher
-- score is a better match, and a secret with no scope matches each path with
-- the lowest score. Compare scores only with each other. 'Nothing' means that
-- no secret matches.
lookupSecret :: Connection -> Text -> Text -> IO (Maybe (Secret, Int64))
lookupSecret conn path kind = withConnectionHandle conn \native -> do
  casts <- instanceCastFactory (connectionInstance conn)
  alloca \score -> do
    found <-
      withText path \pathText pathLength -> withText kind \kindText kindLength ->
        copyOptionalSecret
          (InstanceFactory casts)
          (output (\slot -> c_duckdb_v2_connection_lookup_secret native pathText pathLength kindText kindLength slot score))
    case found of
      Nothing -> pure Nothing
      Just value -> Just . (,) value . fromIntegral <$> peek score

-- | A secret type and its provider. @CREATE SECRET (TYPE name, ...)@ runs
-- 'secretTypeCreate' for this type and provider. Its argument has the
-- properties and the scope of the statement, and its options as
-- 'secretValues'. 'secretTypeParameters' declares the options and their types.
-- The function gives the keys to store with their values, and the keys whose
-- values @duckdb_secrets()@ hides. The statement fixes the properties and the
-- scope of the stored secret.
data SecretType = SecretType
  { secretTypeName :: Text
  , secretTypeProvider :: Text
  , secretTypeDefault :: Bool
  -- ^ Whether this provider is the default of the type. Only the first
  -- provider of a type can be its default.
  , secretTypeParameters :: [(Text, TypeDeclaration)]
  , secretTypeCreate :: Secret -> IO ([(Text, FieldValue)], [Text])
  }

-- | Register a secret type and its provider on the instance of a connection.
-- Each connection of the instance can then create secrets of the type. A
-- registration takes effect at once, also in a transaction.
registerSecretType :: Connection -> SecretType -> IO ()
registerSecretType conn = registerSecretTypeOn (ConnectionTarget conn)

-- | Register a secret type on a connection or a loading extension.
registerSecretTypeOn :: RegistrationTarget -> SecretType -> IO ()
registerSecretTypeOn target SecretType{secretTypeName, secretTypeProvider, secretTypeDefault, secretTypeParameters, secretTypeCreate} = do
  casts <- targetCastFactory target
  let create input result _ context err = runCallback err $ withContextFactory context \factory -> do
        request <- readSecret (callbackReadFactory casts factory) input
        (values, redacted) <- secretTypeCreate request
        writeKeys factory result values redacted
  withTarget
    target
    c_duckdb_v2_secret_function_create
    c_duckdb_v2_secret_function_destroy
    c_duckdb_v2_connection_register_secret_function
    c_duckdb_v2_extension_register_secret_function
    \function register ->
      withCallbackResources
        (pure ())
        ( \allocate ->
            installAll
              [ install
                  allocate
                  DuckDBV2SecretCreateCallbackFn
                  (DuckDBV2SecretCreateCallbackFn_Aux create)
                  (c_duckdb_v2_secret_function_set_create_callback function)
              ]
        )
        (attachOpaque (c_duckdb_v2_secret_function_set_user_data function))
        \installCallbacks -> do
          withText secretTypeName \text textLength -> checked (c_duckdb_v2_secret_function_set_type function text textLength)
          withText secretTypeProvider \text textLength -> checked (c_duckdb_v2_secret_function_set_provider function text textLength)
          checked (c_duckdb_v2_secret_function_set_default function (if secretTypeDefault then 1 else 0))
          withSecretFactory target \factory ->
            forM_ secretTypeParameters \(name, dtype) -> withTypeDeclaration factory dtype \logical ->
              withText name \text textLength -> checked (c_duckdb_v2_secret_function_add_named_parameter function text textLength logical)
          installCallbacks
          register
  where
    withSecretFactory (ConnectionTarget conn) action = withConnectionHandle conn \native -> withConnectionFactory native action
    withSecretFactory (ExtensionTarget _ context) action = withContextFactory context action

-- | Map a conflict rule to its native value.
conflictToNative :: SecretConflict -> DuckDBV2SecretOnConflict
conflictToNative = \case
  SecretConflictError -> DuckDBV2SecretOnConflictError
  SecretConflictIgnore -> DuckDBV2SecretOnConflictIgnore
  SecretConflictReplace -> DuckDBV2SecretOnConflictReplace

-- | Copy an owned secret that a call can give as a null handle.
copyOptionalSecret :: ReadFactory -> IO DuckDBV2SecretHandle -> IO (Maybe Secret)
copyOptionalSecret factory acquire =
  bracket acquire (destroy c_duckdb_v2_secret_destroy) \handle ->
    if handle == nullHandle then pure Nothing else Just <$> readSecret factory handle

-- | Copy the properties, scope, and keys of a borrowed secret.
readSecret :: ReadFactory -> DuckDBV2SecretHandle -> IO Secret
readSecret factory handle = do
  [kind, provider, name, storage, persistType] <- forM properties \property ->
    outputText (c_duckdb_v2_secret_get_property handle property)
  scopeCount <- output (c_duckdb_v2_secret_get_scope_count handle)
  scope <- forM (indices scopeCount) \index -> outputText (c_duckdb_v2_secret_get_scope handle index)
  keyCount <- output (c_duckdb_v2_secret_get_key_count handle)
  keys <- forM (indices keyCount) \index -> outputText (c_duckdb_v2_secret_get_key handle index)
  values <- forM keys \key -> withText key \text textLength ->
    bracket (output (c_duckdb_v2_secret_get_value handle text textLength)) destroyValue \value ->
      (,) key <$> materializeValue factory value
  redacted <- fmap concat $ forM keys \key -> withText key \text textLength -> do
    hidden <- output (c_duckdb_v2_secret_is_key_redacted handle text textLength)
    pure [key | hidden /= 0]
  pure (Secret kind provider name storage persistType scope values redacted)

-- | Write the properties, scope, and keys of a new secret. An empty property
-- is not written.
writeSecret :: DuckDBV2FactoryHandle -> DuckDBV2SecretHandle -> Secret -> IO ()
writeSecret factory handle Secret{secretType, secretProvider, secretName, secretStorage, secretPersistType, secretScope, secretValues, secretRedactedKeys} = do
  forM_ (zip properties [secretType, secretProvider, secretName, secretStorage, secretPersistType]) \(property, value) ->
    unless (Text.null value) $
      withText value \text textLength -> checked (c_duckdb_v2_secret_set_property handle property text textLength)
  forM_ secretScope \prefix -> withText prefix \text textLength -> checked (c_duckdb_v2_secret_add_scope handle text textLength)
  writeKeys factory handle secretValues secretRedactedKeys

-- | Write keys and their values, and the names of redacted keys, to a borrowed
-- secret.
writeKeys :: DuckDBV2FactoryHandle -> DuckDBV2SecretHandle -> [(Text, FieldValue)] -> [Text] -> IO ()
writeKeys factory handle values redacted = do
  forM_ values \(key, value) -> bracket (fieldValueDuckValue factory value) destroyValue \native ->
    withText key \text textLength -> checked (c_duckdb_v2_secret_set_value handle text textLength native)
  forM_ redacted \key -> withText key \text textLength -> checked (c_duckdb_v2_secret_add_redacted_key handle text textLength)

-- | The string properties of a secret, in the order of the fields of t'Secret'.
properties :: [DuckDBV2SecretProperty]
properties =
  [ DuckDBV2SecretPropertyType
  , DuckDBV2SecretPropertyProvider
  , DuckDBV2SecretPropertyName
  , DuckDBV2SecretPropertyStorage
  , DuckDBV2SecretPropertyPersistType
  ]
