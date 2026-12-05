# Universal Reference-Anchored Geo-Addressing Engine (v1.1 — Option A)

## R Shiny Application Technical & User Documentation

## 1. Overview & Architecture

The **R Shiny Geo-Addressing Studio (`app.R`)** is an interactive, self-contained municipal addressing and batch ingestion application built in R. It implements the **v1.1 Option A Geo-Addressing Standard** for Nepal—supporting urban street corridors, divided highway carriageways with optional directional suffixes (`N`, `S`, `E`, `W`), off-street dense alleys (`[Road_m]-[Walk_m][L/R]`), and rural/mountain proximity settlements (`[Dist_m]-[PropDir]-[RefCityDir]`).

### Key Capabilities

* **Three-Tier Relational Workflow:**

  1. **Street References Master (`Street_References_Master.csv`):** Normalizes directed road corridors (`Start -> End`), calculates segment lengths (`SegmentLength_m`), determines travel direction, and auto-computes city centers and reference bearings (`RefDirFromCityCenter`).

  2. **Initial Address Master Book (`address_master.csv`):** Populates canonical addresses (`AD001`–`AD038`) and registers their uniqueness keys in memory.

  3. **Batch Ingestion & Deduplication (`New_address_Added.csv`):** Processes newly surveyed properties against the Master Book, applying parity-preserving **`+2m`** offsets whenever a collision occurs.

* **Plug-and-Play Sample Mode + Custom CSV Upload:** Automatically loads bundled sample CSVs in the working directory on startup or accepts custom municipal uploads via sidebar file pickers.

* **Interactive Multi-Tile Leaflet GIS Map:** Displays street polylines, orange reference anchor nodes, and color-coded property pins (`UNIQUE` vs. `OFFSET_+2m`) with zero-API-key tile providers (OpenStreetMap, CartoDB Positron, Esri World Street Map, and Esri Satellite Imagery).

* **One-Click CSV Exports:** Exports clean, analysis-ready CSVs for every stage of the pipeline.

## 2. Installation & Quick Start

### 2.1 System Prerequisites

* **R** (version 4.1 or higher recommended)

* **RStudio** (optional, recommended for local execution)

### 2.2 Required R Packages

Run the following command once in your R console to install all dependencies:

```r
install.packages(c("shiny", "bslib", "DT", "leaflet", "dplyr", "stringr"))
```

### 2.3 Directory Structure & Launching the App

Place `app.R` and the three sample CSV files in the same folder:

```text
GeoAddress_RShiny_V1.1/
├── app.R
├── Street_References_Master.csv
├── address_master.csv
└── New_address_Added.csv
```

Launch the application from R or RStudio:

```r
setwd("path/to/GeoAddress_RShiny_V1.1")
shiny::runApp()
```

## 3. Core Numbering & Deduplication Rules (v1.1 — Option A)

### 3.1 Option A: Direction-of-Travel Parity per Carriageway

Each street segment is defined as a directed vector from **`ReferencePointStart`** (`0 m`) to **`ReferencePointEnd`**:

* **Left Side (`L`)** facing from `Start -> End` $\rightarrow$ **ODD** numbers (`1, 3, 5, ...`).

* **Right Side (`R`)** facing from `Start -> End` $\rightarrow$ **EVEN** numbers (`2, 4, 6, ...`).

* **Optional Street Directional Suffix (`N`, `S`, `E`, `W`):** When a municipality registers a divided highway by traffic direction (e.g., `Airport Marg E` vs. `Airport Marg W`), the directional suffix is preserved on the street name (`BaseStreetName` + `StreetDirectionSuffix`), and `resolve_carriageway()` prevents cross-matching opposite carriageways. Undivided roads omit the suffix cleanly (e.g., `71 Dhangadhi Main Rd, Dhangadhi`).

### 3.2 Off-Street Alley Combo Addressing (`[Road_m]-[Walk_m][L/R]`)

When `NearestRoadCoordinates` differs from `PropertyCoordinates`:

* The engine computes the walking distance `WalkOffset_m` in meters between the motorable curb point and the building entrance.

* If `WalkOffset_m` is **below** the configurable **Off-Street Walk Threshold** (default `5 m`), the property receives a clean road-frontage number (e.g., `20 Ramshah Path, Kathmandu`).

* If `WalkOffset_m >= 5 m`, the secondary walk distance and turn side (`L` or `R`) are appended (e.g., `431-26L Bag Bazaar Rd, Kathmandu`).

### 3.3 Rural & Landmark Proximity Mode (`[Dist_m]-[PropDir]-[RefCityDir]`)

For settlements labeled `Temporary, Proximity` or where `SegmentLength_m == 0`:

* **City Center Calculation:** `prepare_street_registry()` computes each city's centroid from all registered reference points in that city (unless overridden via the `CityCenterCoordinates` column or the sidebar override box).

* **Two-Part Compass Tagging:**

  1. `PropDir`: 8-point compass direction (`N`, `NE`, `E`, `SE`, `S`, `SW`, `W`, `NW`) from `ReferencePointStart` to `PropertyCoordinates`.

  2. `RefCityDir`: 8-point compass direction from `CityCenterCoords` to `ReferencePointStart` (`C` if within `1 m` of the city center).

* **Example:** `117-N-C Lumle village, Lumle (Ref: Lumle center)` means `117 m` North (`N`) of `Lumle center`, which sits at the Center (`C`) of Lumle.

### 3.4 Collision Resolution (`+2m` Step Offset)

* The R hash environment (`existing_env`) tracks uniqueness keys across both the initial Master Book and incoming Batch records:

  * **Street Corridor Key:** `(City, StreetName, CandidateNumber, WalkPart, UnitPart)`

  * **Proximity Key:** `(City, StreetName, ReferencePointStart, PropDir, CandidateNumber, WalkPart, UnitPart)`

* Whenever a duplicate key is detected, `offset_m` increments by **`+2m`** (`+2m`, `+4m`, `+6m`...) until a unique number is found—strictly preserving `ODD`/`EVEN` side parity.

## 4. Input CSV Schemas

### 4.1 Street References Master (`Street_References_Master.csv`)

| Column Name | Required | Description | 
| ----- | ----- | ----- | 
| `StreetID` | Optional | Unique corridor ID (auto-generated as `ST001`, `ST002`... if omitted). | 
| `City` | **Yes** | Municipality or locality name. | 
| `Type` | **Yes** | `Permanent, Street` or `Temporary, Proximity`. | 
| `StreetName` (or `Street Name`) | **Yes** | Corridor or locality name (may include trailing `N`, `S`, `E`, or `W`). | 
| `StreetDirectionSuffix` | Optional | Explicit carriageway suffix (`N`, `S`, `E`, `W`) overriding parsed suffix. | 
| `ReferencePointStart` | **Yes** | Name of the `0 m` starting intersection or anchor landmark. | 
| `ReferenceCoordinatesStart` | **Yes** | `"lat, lon"` string of the starting point. | 
| `ReferencePointEnd` | **Yes** | Name of the ending intersection or city limit (repeat start name for proximity). | 
| `ReferenceCoordinatesEnd` | **Yes** | `"lat, lon"` string of the ending point. | 
| `CityCenterCoordinates` | Optional | Explicit `"lat, lon"` city center override for bearing calculation. | 

### 4.2 Address Master Book & New Batch (`address_master.csv`, `New_address_Added.csv`)

| Column Name | Required | Description | 
| ----- | ----- | ----- | 
| `AddressID` | Optional | Existing ID (auto-assigned `AD001`, `AD002`... if omitted). | 
| `City` | **Yes** | Municipality or locality name. | 
| `Type` | **Yes** | `Permanent, Street` or `Temporary, Proximity`. | 
| `StreetName` (or `Street ot locality name`) | **Yes** | Street or locality name matching the Street Registry. | 
| `PropertyCoordinates` (or `Property google point`) | **Yes** | `"lat, lon"` string of the building entrance. | 
| `NearestRoadCoordinates` (or `Nearest Road Point`) | Optional | `"lat, lon"` string of the vehicle drop-off point on the road. | 
| `UnitSuffix` (or `Unit` / `Floor`) | Optional | Sub-unit identifier such as `GF`, `1B`, or `Flat-3`. | 

## 5. User Interface Walkthrough

### 5.1 Sidebar Controls

* **Use bundled sample CSVs:** Automatically loads `Street_References_Master.csv`, `address_master.csv`, and `New_address_Added.csv` from the application directory. Uploading a custom file overrides the corresponding sample file.

* **Off-Street Walk Threshold (m):** Slider (`1 m` to `25 m`, default `5 m`) controlling when off-street walk codes (`-26L`) appear.

* **City Center Overrides:** Multi-line text input (`City = lat, lon`) allowing municipal planners to lock an official administrative center (e.g., `Dhangadhi = 28.7045, 80.5665`).

### 5.2 Summary Value Boxes & Workspace Tabs

* **Top KPI Cards:** Display live counts for *Registered Corridors / Anchors*, *Initial Master Addresses*, *New Batch Processed*, and *Total Updated Master Book*.

* **Tab 1 — New Batch Output:** Searchable `DT` table of newly processed addresses (`AD039`–`AD076`) with **Download New Batch Output CSV**.

* **Tab 2 — Updated Master Book:** Combined table (`AD001`–`AD076`) merging initial master records and deduplicated batch additions.

* **Tab 3 — Initial Master Book:** Baseline master records (`AD001`–`AD038`).

* **Tab 4 — Normalized Street Registry:** Standardized street vectors with computed `SegmentLength_m`, `TravelDirection`, `CityCenterCoords`, and `RefDirFromCityCenter`.

* **Tab 5 — Interactive Map View:**

  * **Filter Map by City / Locality:** Zooms and filters polylines, orange anchor markers, and color-coded property markers (`UNIQUE` in teal, `OFFSET_+2m` in red/blue).

  * **Base Map Tiles:** Switch between *OpenStreetMap (Default)*, *CartoDB Positron*, *Esri World Street Map*, and *Esri Satellite Imagery*—all configured with direct tile URLs requiring no external API key.

## 6. Code Function Reference (`app.R`)

| Function | Purpose | 
| ----- | ----- | 
| `parse_coord(val)` | Safely parses `"lat, lon"` strings into numeric 2-element vectors `c(lat, lon)`, returning `NULL` on blank/`NA` entries. | 
| `haversine_m(p1, p2)` | Computes WGS-84 great-circle surface distance in meters ($R = 6,371,000\text{ m}$). | 
| `initial_bearing_deg(p1, p2)` | Computes clockwise forward azimuth $[0^\circ, 360^\circ)$ from `p1` to `p2`. | 
| `cardinal_8(bearing)` | Maps azimuth degrees to 1- or 2-letter compass codes (`N`, `NE`, `E`, `SE`, `S`, `SW`, `W`, `NW`). | 
| `project_onto_segment(p, a, b)` | Projects point `p` onto local tangent-plane vector `a -> b`, returning along-track distance, perpendicular offset, and `L`/`R` side via 2D cross product. | 
| `apply_parity(dist_m, side)` | Enforces Option A parity: Left (`L`) $\rightarrow$ `ODD`, Right (`R`) $\rightarrow$ `EVEN`. | 
| `prepare_street_registry(df, custom_centers)` | Cleans CSV headers, splits street names and directional suffixes, computes segment lengths, and derives city center centroids and `RefDirFromCityCenter`. | 
| `resolve_carriageway(...)` | Matches each property to the best street corridor using normalized core names, directional suffix penalty (`+2500`), and perpendicular proximity. | 
| `compute_single_row(...)` | Generates the formatted address string, evaluates uniqueness in `existing_env`, and applies `+2m` parity-preserving offsets on collision. | 
| `assign_batch_addresses(...)` | Orchestrates full pipeline execution across the Street Registry, Initial Master Book, and New Batch CSV. | 