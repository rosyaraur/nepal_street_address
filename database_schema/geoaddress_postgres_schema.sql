-- ============================================================================
-- Universal Reference-Anchored Geo-Addressing System (Option A)
-- PostgreSQL 17+ / PostGIS-Ready Production Database Schema
-- ============================================================================

-- Optional: Enable PostGIS if available for native spatial indexing & routing
-- CREATE EXTENSION IF NOT EXISTS postgis;

CREATE SCHEMA IF NOT EXISTS geoaddress;
SET search_path TO geoaddress, public;

-- ============================================================================
-- 1. ENUMERATED TYPES & DOMAINS
-- ============================================================================

CREATE TYPE addressing_mode_enum AS ENUM (
    'Permanent, Street',
    'Temporary, Proximity'
);

CREATE TYPE direction_suffix_enum AS ENUM (
    'N', 'S', 'E', 'W'
);

CREATE TYPE compass_8_enum AS ENUM (
    'N', 'NE', 'E', 'SE', 'S', 'SW', 'W', 'NW', 'C'
);

CREATE TYPE parity_side_enum AS ENUM (
    'L', -- Left of Start -> End travel direction (ODD)
    'R'  -- Right of Start -> End travel direction (EVEN)
);

-- ============================================================================
-- 2. MUNICIPALITIES / PALIKAS (Jurisdiction & Center Anchor Registry)
-- ============================================================================

CREATE TABLE municipalities (
    municipality_id     BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    city_name           VARCHAR(120) NOT NULL UNIQUE,
    province_name       VARCHAR(80),
    district_name       VARCHAR(80),
    palika_type         VARCHAR(40) CHECK (palika_type IN (
                            'Metropolitan City',
                            'Sub-Metropolitan City',
                            'Municipality',
                            'Rural Municipality'
                        )),
    center_lat          DOUBLE PRECISION NOT NULL CHECK (center_lat BETWEEN -90 AND 90),
    center_lon          DOUBLE PRECISION NOT NULL CHECK (center_lon BETWEEN -180 AND 180),
    default_walk_thresh_m INTEGER NOT NULL DEFAULT 5 CHECK (default_walk_thresh_m >= 0),
    created_at          TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    updated_at          TIMESTAMPTZ NOT NULL DEFAULT NOW()
);

-- ============================================================================
-- 3. STREET CORRIDORS & PROXIMITY REFERENCE ANCHORS
-- ============================================================================

CREATE TABLE street_references (
    street_ref_id           BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    street_code             VARCHAR(32) NOT NULL UNIQUE, -- e.g., ST001
    municipality_id         BIGINT NOT NULL REFERENCES municipalities(municipality_id) ON DELETE RESTRICT,
    ward_no                 INTEGER CHECK (ward_no > 0),
    addressing_mode         addressing_mode_enum NOT NULL DEFAULT 'Permanent, Street',
    
    -- Normalized naming & Option A carriageway directional suffix
    base_street_name        VARCHAR(160) NOT NULL,
    direction_suffix        direction_suffix_enum, -- Optional N/S/E/W for divided/branching roads
    canonical_street_name   VARCHAR(180) GENERATED ALWAYS AS (
        CASE
            WHEN direction_suffix IS NOT NULL THEN base_street_name || ' ' || direction_suffix::text
            ELSE base_street_name
        END
    ) STORED,

    -- Start & End Anchors
    ref_point_start_name    VARCHAR(180) NOT NULL,
    start_lat               DOUBLE PRECISION NOT NULL CHECK (start_lat BETWEEN -90 AND 90),
    start_lon               DOUBLE PRECISION NOT NULL CHECK (start_lon BETWEEN -180 AND 180),
    
    ref_point_end_name      VARCHAR(180),
    end_lat                 DOUBLE PRECISION CHECK (end_lat BETWEEN -90 AND 90),
    end_lon                 DOUBLE PRECISION CHECK (end_lon BETWEEN -180 AND 180),

    -- Optional curved-road polyline waypoints stored as ordered JSONB array:
    -- e.g., [{"seq": 1, "lat": 27.708, "lon": 85.321}, ...]
    polyline_waypoints      JSONB NOT NULL DEFAULT '[]'::jsonb,

    -- Precomputed corridor geometry metadata
    segment_length_m        NUMERIC(10, 2) NOT NULL DEFAULT 0.00 CHECK (segment_length_m >= 0),
    travel_direction        compass_8_enum,
    ref_dir_from_center     compass_8_enum NOT NULL DEFAULT 'C',

    is_active               BOOLEAN NOT NULL DEFAULT TRUE,
    created_at              TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    updated_at              TIMESTAMPTZ NOT NULL DEFAULT NOW(),

    CONSTRAINT chk_street_end_coords CHECK (
        (addressing_mode = 'Temporary, Proximity')
        OR (end_lat IS NOT NULL AND end_lon IS NOT NULL)
    )
);

CREATE INDEX idx_street_refs_muni ON street_references(municipality_id);
CREATE INDEX idx_street_refs_canonical ON street_references(municipality_id, lower(canonical_street_name));
CREATE INDEX idx_street_refs_coords ON street_references(start_lat, start_lon);

-- ============================================================================
-- 4. MASTER ADDRESS REGISTRY (Buildings, Entrances & Multi-Unit Dwellings)
-- ============================================================================

CREATE TABLE address_master (
    address_pk              BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    address_code            VARCHAR(32) NOT NULL UNIQUE, -- e.g., AD001
    municipality_id         BIGINT NOT NULL REFERENCES municipalities(municipality_id) ON DELETE RESTRICT,
    street_ref_id           BIGINT NOT NULL REFERENCES street_references(street_ref_id) ON DELETE RESTRICT,
    ward_no                 INTEGER CHECK (ward_no > 0),

    -- Property Entrance Pin (Required) & Nearest Motorable Road Drop-Off Pin (Optional/Combo)
    property_lat            DOUBLE PRECISION NOT NULL CHECK (property_lat BETWEEN -90 AND 90),
    property_lon            DOUBLE PRECISION NOT NULL CHECK (property_lon BETWEEN -180 AND 180),
    nearest_road_lat        DOUBLE PRECISION CHECK (nearest_road_lat BETWEEN -90 AND 90),
    nearest_road_lon        DOUBLE PRECISION CHECK (nearest_road_lon BETWEEN -180 AND 180),

    -- Geodesic Computation Breakdown
    dist_from_start_m       NUMERIC(10, 2) NOT NULL CHECK (dist_from_start_m >= 0),
    base_road_number        INTEGER NOT NULL CHECK (base_road_number >= 1),
    collision_offset_m      INTEGER NOT NULL DEFAULT 0 CHECK (collision_offset_m >= 0 AND collision_offset_m % 2 = 0),
    final_road_number       INTEGER GENERATED ALWAYS AS (base_road_number + collision_offset_m) STORED,

    -- Side Parity & Off-Street Walk Offset ([Road_m]-[Walk_m][L/R])
    road_side               parity_side_enum, -- L = ODD, R = EVEN (NULL for Proximity mode)
    walk_offset_m           INTEGER NOT NULL DEFAULT 0 CHECK (walk_offset_m >= 0),
    walk_turn_side          parity_side_enum, -- L or R turn off main road when walk_offset_m >= threshold
    prop_dir_from_ref       compass_8_enum,   -- Used in Temporary, Proximity mode (e.g., E, NW)

    -- Optional Apartment / Floor / Gate Sub-Unit Suffix (e.g., GF, 1B, Flat-3)
    unit_suffix             VARCHAR(32),

    -- Canonical Formatted Address & Deduplication Status
    generated_address       TEXT NOT NULL,
    registry_status         VARCHAR(32) NOT NULL DEFAULT 'UNIQUE', -- UNIQUE or OFFSET_+2m, etc.

    -- Cadastral & Lifecycle Metadata
    kitta_parcel_no         VARCHAR(64), -- Optional link to Survey Dept Mero Kitta parcel
    building_use            VARCHAR(64), -- Residential, Commercial, Hospital, School, Govt
    is_verified             BOOLEAN NOT NULL DEFAULT FALSE,
    superseded_by_pk        BIGINT REFERENCES address_master(address_pk),
    created_at              TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    updated_at              TIMESTAMPTZ NOT NULL DEFAULT NOW(),

    -- Option A Parity Integrity Constraint: Left = ODD, Right = EVEN
    CONSTRAINT chk_option_a_parity CHECK (
        road_side IS NULL
        OR (road_side = 'L' AND (base_road_number % 2 = 1))
        OR (road_side = 'R' AND (base_road_number % 2 = 0))
    )
);

-- Uniqueness Guarantee Scoped by Municipality, Corridor, Anchor, Bearing, Number, Walk & Unit
CREATE UNIQUE INDEX uq_address_master_canonical
    ON address_master (
        municipality_id,
        street_ref_id,
        COALESCE(prop_dir_from_ref::text, ''),
        final_road_number,
        walk_offset_m,
        COALESCE(walk_turn_side::text, ''),
        COALESCE(lower(unit_suffix), '')
    )
    WHERE superseded_by_pk IS NULL;

CREATE INDEX idx_address_master_muni ON address_master(municipality_id);
CREATE INDEX idx_address_master_street ON address_master(street_ref_id);
CREATE INDEX idx_address_master_prop_coords ON address_master(property_lat, property_lon);
CREATE INDEX idx_address_master_road_coords ON address_master(nearest_road_lat, nearest_road_lon);
CREATE INDEX idx_address_master_search ON address_master USING gin (to_tsvector('simple', generated_address));

-- ============================================================================
-- 5. AUDIT & MIGRATION LOG (Tracks Rural Proximity -> Permanent Street Upgrades)
-- ============================================================================

CREATE TABLE address_audit_log (
    audit_id            BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    address_pk          BIGINT NOT NULL REFERENCES address_master(address_pk) ON DELETE CASCADE,
    action_type         VARCHAR(32) NOT NULL CHECK (action_type IN (
                            'CREATED', 'COLLISION_OFFSET', 'UPGRADED_TO_STREET', 'UNIT_ADDED', 'VERIFIED'
                        )),
    old_address         TEXT,
    new_address         TEXT NOT NULL,
    changed_by          VARCHAR(100) NOT NULL DEFAULT CURRENT_USER,
    notes               TEXT,
    changed_at          TIMESTAMPTZ NOT NULL DEFAULT NOW()
);

CREATE INDEX idx_audit_address_pk ON address_audit_log(address_pk);

-- ============================================================================
-- 6. HELPER FUNCTION: HAVERSINE GEODESIC DISTANCE (METERS)
-- ============================================================================

CREATE OR REPLACE FUNCTION haversine_meters(
    lat1 DOUBLE PRECISION,
    lon1 DOUBLE PRECISION,
    lat2 DOUBLE PRECISION,
    lon2 DOUBLE PRECISION
) RETURNS DOUBLE PRECISION
LANGUAGE sql
IMMUTABLE
STRICT
AS $$
    SELECT 2.0 * 6371000.0 * ASIN(
        LEAST(1.0, SQRT(
            POWER(SIN(RADIANS(lat2 - lat1) / 2.0), 2) +
            COS(RADIANS(lat1)) * COS(RADIANS(lat2)) *
            POWER(SIN(RADIANS(lon2 - lon1) / 2.0), 2)
        ))
    );
$$;

-- ============================================================================
-- 7. MUNICIPAL DISPATCH & REGISTRY VIEW (CSV / API Export Ready)
-- ============================================================================

CREATE OR REPLACE VIEW vw_municipal_address_registry AS
SELECT
    am.address_code                         AS "AddressID",
    m.city_name                             AS "City",
    am.ward_no                              AS "WardNo",
    sr.addressing_mode::text                AS "Type",
    sr.street_code                          AS "StreetID",
    sr.canonical_street_name                AS "StreetName",
    sr.direction_suffix::text               AS "StreetDirectionSuffix",
    sr.ref_dir_from_center::text            AS "RefDirFromCityCenter",
    sr.ref_point_start_name                 AS "ReferencePointStart",
    sr.ref_point_end_name                   AS "ReferencePointEnd",
    ROUND(am.property_lat::numeric, 6) || ', ' || ROUND(am.property_lon::numeric, 6) AS "PropertyCoordinates",
    CASE
        WHEN am.nearest_road_lat IS NOT NULL AND am.nearest_road_lon IS NOT NULL
        THEN ROUND(am.nearest_road_lat::numeric, 6) || ', ' || ROUND(am.nearest_road_lon::numeric, 6)
        ELSE NULL
    END                                     AS "NearestRoadCoordinates",
    am.dist_from_start_m                    AS "DistFromStart_m",
    am.walk_offset_m                        AS "WalkOffset_m",
    am.road_side::text                      AS "RoadSide",
    am.walk_turn_side::text                 AS "WalkTurnSide",
    am.collision_offset_m                   AS "MeterOffsetApplied_m",
    am.unit_suffix                          AS "UnitSuffix",
    am.generated_address                    AS "GeneratedAddress",
    am.registry_status                      AS "RegistryStatus",
    am.kitta_parcel_no                      AS "KittaParcelNo",
    am.is_verified                          AS "IsVerified"
FROM address_master am
JOIN municipalities m ON m.municipality_id = am.municipality_id
JOIN street_references sr ON sr.street_ref_id = am.street_ref_id
WHERE am.superseded_by_pk IS NULL;
