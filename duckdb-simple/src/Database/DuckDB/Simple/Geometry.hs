{-# LANGUAGE StrictData #-}

-- |
-- Module      : Database.DuckDB.Simple.Geometry
-- Description : Raw geometry and geography values and conversion to 'G.Geometry' from @geometry-simple@.
module Database.DuckDB.Simple.Geometry (
  RawGeometry (..),
  fromRawGeometry,
  toRawGeometry,
  RawGeography (..),
  fromRawGeography,
  toRawGeography,
) where

import Data.ByteString (ByteString)
import qualified Data.Geometry as G
import Data.Geometry.WKB (decodeWKB, encodeWKB)
import Data.Text (Text)

-- | ISO WKB bytes with an optional CRS definition.
-- The definition can be an identifier, a custom name, or WKT2\/PROJJSON text.
-- Reading this type copies the bytes without decoding the coordinates.
-- A parameter of this type binds as a GEOMETRY value with the CRS
-- 'rawGeometryCRS'. DuckDB then casts it to the type of the parameter. A value
-- without a CRS takes the CRS of the target. A target without a CRS removes the
-- CRS of the value. A target with another CRS raises an error. Use
-- @Maybe RawGeometry@ for SQL NULL. A @SizedArray@, a list, or a typed row cannot
-- hold this type. A STRUCT, TUPLE, or UNION parameter binds a @FieldGeometry@
-- value with its CRS. A VARIANT parameter binds one only when it has no CRS. See
-- Note [Raw GEOMETRY parameters] in "Database.DuckDB.Simple.ToField".
-- Parameters accept custom CRS labels, including in composite types. Binding a
-- blank label or a label containing NUL raises an @SQLError@. Typed registrations
-- require a recognized name or a full definition.
-- DuckDB can normalize the byte order and CRS definition during import.
-- The pinned native API requires the same Z/M dimensions for all collection
-- members, including empty members. Native import rejects mixed member layouts.
-- The standalone WKB codec preserves these layouts.
-- Derived equality compares the bytes and CRS, not spatial equivalence.
data RawGeometry = RawGeometry
  { rawGeometryWKB :: ByteString
  , rawGeometryCRS :: Maybe Text
  }
  deriving (Eq, Show, Read)

-- | Decode owned WKB with the standalone codec. The shape does not store CRS
-- metadata. Empty multi-geometries and collections have no layout tag in the
-- decoded representation. Keep the raw value when these details are needed.
fromRawGeometry :: RawGeometry -> Either String G.Geometry
fromRawGeometry = decodeWKB . rawGeometryWKB

-- | Encode a shape as ISO WKB with no CRS. Set 'rawGeometryCRS' on the result
-- to give the value a CRS definition. This does not transform
-- the coordinates. The standalone codec can encode mixed collection layouts
-- that the pinned native API rejects during import.
toRawGeometry :: G.Geometry -> Either String RawGeometry
toRawGeometry shape = (`RawGeometry` Nothing) <$> encodeWKB shape

-- | ISO WKB bytes of a GEOGRAPHY value, with an optional CRS definition. The X
-- coordinate is the longitude and the Y coordinate is the latitude, in degrees
-- on a sphere. DuckDB requires the longitude in [-180, 180] and the latitude in
-- [-90, 90]. A parameter with a value outside these ranges raises an
-- @SQLError@ of the type @ErrorInputInvalid@.
-- Reading this type copies the bytes without decoding the coordinates.
-- A parameter of this type binds as a GEOGRAPHY value with the CRS
-- 'rawGeographyCRS'. The CRS rules of t'RawGeometry' apply to GEOGRAPHY in the
-- same way. A STRUCT, TUPLE, or UNION parameter binds a @FieldGeography@ value
-- with its CRS. A VARIANT parameter binds one only when it has no CRS. A
-- @SizedArray@, a list, or a typed row cannot hold this type. See
-- Note [Raw GEOMETRY parameters] in "Database.DuckDB.Simple.ToField".
-- A GEOGRAPHY column does not read as t'RawGeometry', and a GEOMETRY column
-- does not read as this type. Write @c::GEOMETRY@ or @c::GEOGRAPHY@ in SQL.
-- Derived equality compares the bytes and CRS, not spatial equivalence.
data RawGeography = RawGeography
  { rawGeographyWKB :: ByteString
  , rawGeographyCRS :: Maybe Text
  }
  deriving (Eq, Show, Read)

-- | Decode owned WKB with the standalone codec, as 'fromRawGeometry' does. The
-- shape does not store CRS metadata.
fromRawGeography :: RawGeography -> Either String G.Geometry
fromRawGeography = decodeWKB . rawGeographyWKB

-- | Encode a shape as ISO WKB with no CRS, as 'toRawGeometry' does. The
-- function does not check the longitude and latitude ranges. DuckDB checks them
-- when the value binds.
toRawGeography :: G.Geometry -> Either String RawGeography
toRawGeography shape = (`RawGeography` Nothing) <$> encodeWKB shape
