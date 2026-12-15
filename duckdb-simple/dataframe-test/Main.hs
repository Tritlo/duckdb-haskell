{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      : Main
-- Description : Consume DuckDB Arrow batches with the dataframe library.
module Main (main) where

import Control.Exception (try)
import Data.Coerce (coerce)
import Data.Int (Int64)
import qualified Data.Text as Text
import Data.Void (Void)
import DataFrame.Core ((=:))
import qualified DataFrame.Core as DataFrame
import qualified DataFrame.IO.Arrow as DataFrameArrow
import Database.DuckDB.FFI.V2 (ArrowArray (..), ArrowSchema (..))
import Database.DuckDB.Simple
import qualified Database.DuckDB.Simple.Arrow as Arrow
import qualified Database.DuckDB.Simple.Streaming as Streaming
import Foreign.Ptr (Ptr, nullFunPtr)
import Foreign.Storable (peek)
import GHC.Records (getField)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit

-- | Test both execution modes against the same Arrow consumer.
main :: IO ()
main = defaultMain $ testGroup "DataFrame Arrow import" [dataframeTests False, dataframeTests True]

-- | Check data and ownership across successful and failed imports.
dataframeTests :: Bool -> TestTree
dataframeTests streaming =
  testGroup
    (if streaming then "native streaming" else "materialized")
    [ testCase "fromArrowFold imports several batches and remains readable after close" do
        -- Arrange
        let expected = expectedFrame [0 .. 4999]

        -- Act
        actual <- withDb \conn ->
          DataFrameArrow.fromArrowFold (foldArrow conn sampleQuery sampleParams)

        -- Assert
        DataFrame.columnNames actual @?= DataFrame.columnNames expected
        actual @?= expected
    , testCase "per-batch import consumes each Arrow schema and array" do
        -- Arrange
        let expected = expectedFrame [0 .. 4999]

        -- Act
        records <-
          reverse <$> withDb \conn ->
            foldArrow conn sampleQuery sampleParams [] \acc schema array -> do
              liveBefore <- isSchemaLive schema
              frame <- DataFrameArrow.fromArrowBatch schema array
              schemaReleased <- not <$> isSchemaLive schema
              arrayReleased <- isArrayReleased array
              pure ((liveBefore, schemaReleased, arrayReleased, frame) : acc)
        let actual = DataFrameArrow.concatBatches [frame | (_, _, _, frame) <- records]

        -- Assert
        assertBool "multiple native batches" (length records > 1)
        assertBool "each batch started with an unreleased schema" (all (\(live, _, _, _) -> live) records)
        assertBool "each batch released its schema after import" (all (\(_, rel, _, _) -> rel) records)
        assertBool "each batch released its array after import" (all (\(_, _, rel, _) -> rel) records)
        DataFrame.columnNames actual @?= DataFrame.columnNames expected
        actual @?= expected
    , testCase "an unsupported type throws UnsupportedArrowFormat and leaves the connection usable" do
        -- Arrange
        let unsupportedQuery = "SELECT 42::BIGINT AS n, true AS unsupported"

        -- Act
        (result, followUp) <- withDb \conn -> do
          res <-
            try $
              DataFrameArrow.fromArrowFold (foldArrow conn unsupportedQuery ())
          probe <- query_ conn "SELECT 42"
          pure (res, probe :: [Only Int64])

        -- Assert
        result @?= Left (DataFrameArrow.UnsupportedArrowFormat "unsupported" "b")
        followUp @?= [Only 42]
    , testCase "an empty result does not call the consumer" do
        -- Arrange
        let emptyQuery = "SELECT 1::BIGINT AS n WHERE false"

        -- Act
        batchCount <- withDb \conn ->
          foldArrow conn emptyQuery () (0 :: Int) \n schema array -> do
            _ <- DataFrameArrow.fromArrowBatch schema array
            pure (n + 1)

        -- Assert
        batchCount @?= 0
    , testCase "fromArrowFold returns an empty DataFrame for an empty result" do
        -- Arrange
        let emptyQuery = "SELECT 1::BIGINT AS n WHERE false"

        -- Act
        actual <- withDb \conn ->
          DataFrameArrow.fromArrowFold (foldArrow conn emptyQuery ())

        -- Assert
        actual @?= DataFrame.empty
    ]
  where
    sampleQuery :: Query
    sampleQuery =
      Query $
        Text.unlines
          [ "SELECT"
          , "  i::INTEGER AS id,"
          , "  CASE WHEN i % 3 = 0 THEN NULL ELSE i - 2500 END AS \"íslenska_λ\","
          , "  (i::FLOAT / 4)::FLOAT AS small,"
          , "  CASE WHEN i % 5 = 0 THEN NULL ELSE i::DOUBLE / 4 END AS real,"
          , "  CASE WHEN i % 7 = 0 THEN NULL WHEN i % 7 = 1 THEN '' ELSE ? || i::VARCHAR END AS label,"
          , "  NULL::BIGINT AS missing"
          , "FROM range(?::BIGINT) t(i)"
          ]

    sampleParams :: (Text.Text, Int64)
    sampleParams = ("λ\0雪", 5000)

    foldArrow :: (ToRow q) => Connection -> Query -> q -> a -> (a -> Ptr ArrowSchema -> Ptr ArrowArray -> IO a) -> IO a
    foldArrow = if streaming then Streaming.foldArrow else Arrow.foldArrow

-- | Construct the expected values independently of the Arrow buffer layout.
expectedFrame :: [Int] -> DataFrame.DataFrame
expectedFrame rows =
  DataFrame.fromColumns
    [ "id" =: rows
    , "íslenska_λ" =: [if i `rem` 3 == 0 then Nothing else Just (i - 2500) | i <- rows]
    , "small" =: [fromIntegral i / 4 :: Double | i <- rows]
    , "real" =: [if i `rem` 5 == 0 then Nothing else Just (fromIntegral i / 4 :: Double) | i <- rows]
    , "label" =: [label i | i <- rows]
    , "missing" =: [Nothing :: Maybe Int | _ <- rows]
    ]
  where
    label i
      | i `rem` 7 == 0 = Nothing
      | i `rem` 7 == 1 = Just ""
      | otherwise = Just ("λ\0雪" <> Text.pack (show i))

-- | Whether an exported ArrowSchema still holds an unreleased callback.
isSchemaLive :: Ptr ArrowSchema -> IO Bool
isSchemaLive ptr = (/= coerce (nullFunPtr @Void)) . getField @"release" <$> peek ptr

-- | Whether an exported ArrowArray has had its release callback cleared.
isArrayReleased :: Ptr ArrowArray -> IO Bool
isArrayReleased ptr = (== coerce (nullFunPtr @Void)) . getField @"release" <$> peek ptr

-- | Keep native batch ordering deterministic in both execution modes.
withDb :: (Connection -> IO a) -> IO a
withDb = withConnectionWithConfig ":memory:" [("threads", "1")]
