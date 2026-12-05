# Universal Reference-Anchored Geo-Addressing Engine (v1.1 — Option A)
## Python & Streamlit Application Technical & User Documentation

---

## 1. Overview & Architecture

The **Python & Streamlit Geo-Addressing Engine (`geoaddress_app.py` + `geoaddress_engine.py`)** is a modular, browser-based municipal addressing and batch ingestion application built in Python. It implements the **v1.1 Option A Geo-Addressing Standard** for Nepal—supporting urban street corridors, divided highway carriageways with optional directional suffixes (`N`, `S`, `E`, `W`), off-street dense alleys (`[Road_m]-[Walk_m][L/R]`), and rural/mountain proximity settlements (`[Dist_m]-[PropDir]-[RefCityDir]`).

### Modular Two-Layer Design
1. **Core Computation & Registry Engine (`geoaddress_engine.py`):**
   * Pure Python + Pandas + Math geospatial engine decoupled from the UI, making it directly reusable in automated ETL pipelines, FastAPI/REST microservices, or CLI batch jobs.
2. **Interactive Web Interface (`geoaddress_app.py`):**
   * Streamlit frontend providing CSV file uploaders, configurable addressing parameters in the sidebar, interactive multi-tab data inspection, and one-click CSV downloads.

---

## 2. Installation & Quick Start

### 2.1 System Prerequisites
* **Python** 3.9 or higher
* **pip** package manager

### 2.2 Required Python Packages
Install the required dependencies via terminal:

```bash
pip install streamlit pandas
```

### 2.3 Directory Structure & Launching the App
Place `geoaddress_app.py`, `geoaddress_engine.py`, and your input CSV files in the same working folder:

```text
Nepal_GeoAddress_Streamlit_V1.1/
├── geoaddress_app.py
├── geoaddress_engine.py
├── Street_References_Master.csv
├── address_master.csv
└── New_address_Added.csv
```

Launch the Streamlit web application from your terminal:

```bash
cd path/to/Nepal_GeoAddress_Streamlit_V1.1
streamlit run geoaddress_app.py
```

The application will open automatically in your default web browser at `http://localhost:8501`.

---

## 3. Core Numbering & Deduplication Rules (v1.1 — Option A)

### 3.1 Option A: Direction-of-Travel Parity per Carriageway
Each street segment is modeled as a directed vector from **`ReferencePointStart`** ($0\text{ m}$) to **`ReferencePointEnd`**:
* **Left Side (`L`)** facing from `Start -> End` $\rightarrow$ **ODD** numbers ($1, 3, 5, \dots$).
* **Right Side (`R`)** facing from `Start -> End` $\rightarrow$ **EVEN** numbers ($2, 4, 6, \dots$).
* **Optional Street Directional Suffix (`N`, `S`, `E`, `W`):** When a municipality registers a divided highway by traffic direction (e.g., `Airport Marg E` vs. `Airport Marg W`), `split_street_and_suffix()` preserves the directional suffix on the street name (`BaseStreetName` + `StreetDirectionSuffix`), and `resolve_carriageway()` prevents cross-matching opposite-direction carriageways. Undivided roads omit the suffix cleanly (e.g., `71 Dhangadhi Main Rd, Dhangadhi`).

### 3.2 Off-Street Alley Combo Addressing (`[Road_m]-[Walk_m][L/R]`)
When `NearestRoadCoordinates` differs from `PropertyCoordinates`:
* `haversine()` calculates the pedestrian walk distance (`WalkOffset_m`) in meters between the motorable curb point and the building entrance.
* If `WalkOffset_m` is **below** the **Off-Street Walk Threshold** slider (default `5 m`), the property receives a clean road-frontage number (e.g., `20 Ramshah Path, Kathmandu`).
* If `WalkOffset_m >= 5 m`, the secondary walk distance and turn side (`L` or `R`) are appended (e.g., `431-26L Bag Bazaar Rd, Kathmandu`).

### 3.3 Rural & Landmark Proximity Mode (`[Dist_m]-[PropDir]-[RefCityDir]`)
For settlements labeled `Temporary, Proximity` or where `SegmentLength_m == 0`:
* **Automatic City Center Calculation:** `prepare_street_registry()` computes each city's centroid from all registered reference points in that city (unless overridden via the `CityCenterCoordinates` CSV column or the sidebar override box).
* **Two-Part Compass Tagging:**
  1. `PropDir`: 8-point compass bearing (`N`, `NE`, `E`, `SE`, `S`, `SW`, `W`, `NW`) from `ReferencePointStart` to `PropertyCoordinates`.
  2. `RefCityDir`: 8-point compass bearing from `CityCenterCoords` to `ReferencePointStart` (`C` if within $1\text{ m}$ of the city center).
* **Example:** `117-N-C Lumle village, Lumle (Ref: Lumle center)` means $117\text{ m}$ North (`N`) of `Lumle center`, which sits at the Center (`C`) of Lumle.

### 3.4 Collision Resolution (`+2m` Step Offset)
* The Python `existing_keys` set tracks composite uniqueness tuples across both the initial Master Book and incoming Batch records:
  * **Street Corridor Key:** `(city, canon_street, "", "", cand_num, walk_part, unit_part)`
  * **Proximity Key:** `(city, canon_street, ref_key, dir_key, cand_num, walk_part, unit_part)`
* Whenever a duplicate key is detected, `offset_m` increments by **`+2m`** ($+2\text{ m}, +4\text{ m}, +6\text{ m}\dots$) until a unique number is found—strictly preserving `ODD`/`EVEN` side parity.

---

## 4. Input CSV Schemas

### 4.1 Street References Master (`Street_References_Master.csv`)

| Column Name | Required | Description |
| :--- | :--- | :--- |
| `StreetID` | Optional | Unique corridor ID (auto-generated as `ST001`, `ST002`... if omitted). |
| `City` | **Yes** | Municipality or locality name. |
| `Type` | **Yes** | `Permanent, Street` or `Temporary, Proximity`. |
| `StreetName` (or `Street Name`) | **Yes** | Corridor or locality name (may include trailing `N`, `S`, `E`, or `W`). |
| `StreetDirectionSuffix` | Optional | Explicit carriageway suffix (`N`, `S`, `E`, `W`) overriding parsed suffix. |
| `ReferencePointStart` | **Yes** | Name of the $0\text{ m}$ starting intersection or anchor landmark. |
| `ReferenceCoordinatesStart` | **Yes** | `"lat, lon"` string of the starting point. |
| `ReferencePointEnd` | **Yes** | Name of the ending intersection or city limit (repeat start name for proximity). |
| `ReferenceCoordinatesEnd` | **Yes** | `"lat, lon"` string of the ending point. |
| `CityCenterCoordinates` | Optional | Explicit `"lat, lon"` city center override for bearing calculation. |

### 4.2 Address Master Book & New Batch (`address_master.csv`, `New_address_Added.csv`)

| Column Name | Required | Description |
| :--- | :--- | :--- |
| `AddressID` | Optional | Existing ID (auto-assigned `AD001`, `AD002`... if omitted). |
| `City` | **Yes** | Municipality or locality name. |
| `Type` | **Yes** | `Permanent, Street` or `Temporary, Proximity`. |
| `StreetName` (or `Street ot locality name`) | **Yes** | Street or locality name matching the Street Registry. |
| `PropertyCoordinates` (or `Property google point`) | **Yes** | `"lat, lon"` string of the building entrance. |
| `NearestRoadCoordinates` (or `Nearest Road Point`) | Optional | `"lat, lon"` string of the vehicle drop-off point on the road. |
| `UnitSuffix` (or `Unit` / `Floor`) | Optional | Sub-unit identifier such as `GF`, `1B`, or `Flat-3`. |

---

## 5. User Interface Walkthrough (`geoaddress_app.py`)

### 5.1 Sidebar Controls
* **Off-Street Walk Threshold (m):** Slider ($1\text{ m}$ to $25\text{ m}$, default $5\text{ m}$) controlling when off-street walk codes (`-26L`) appear on addresses.
* **Optional City Center Overrides:** Multi-line text area (`City = lat, lon`) allowing municipal planners to lock an official administrative center (e.g., `Dhangadhi = 28.7045, 80.5665`). Leave blank to auto-compute centroids from the Street Registry.

### 5.2 Three-File Uploader & Workspace Tabs
1. **1. Street References Master (CSV):** Upload `Street_References_Master.csv`.
2. **2. Address Master Book (CSV):** Upload `address_master.csv`.
3. **3. New Addresses Batch (CSV):** Upload `New_address_Added.csv`.

Once all three CSVs are uploaded, the app displays a live status banner and populates four interactive workspace tabs:
* **Tab 1 — New Batch Output:** Displays newly processed addresses (`AD039`–`AD076`) with **Download New Batch Output CSV**.
* **Tab 2 — Updated Master Book:** Displays the merged master registry (`AD001`–`AD076`) with **Download Updated Master Book CSV**.
* **Tab 3 — Initial Master Book:** Displays baseline master records (`AD001`–`AD038`).
* **Tab 4 — Normalized Street Registry:** Displays standardized street vectors with computed `SegmentLength_m`, `TravelDirection`, `CityCenterCoords`, and `RefDirFromCityCenter`.

---

## 6. Core Engine Function Reference (`geoaddress_engine.py`)

| Function | Purpose |
| :--- | :--- |
| `parse_coord(val)` | Safely parses `"lat, lon"` strings into `(lat, lon)` float tuples, returning `None` on blank/`NaN` entries. |
| `haversine(p1, p2)` | Computes WGS-84 great-circle surface distance in meters ($R = 6,371,000\text{ m}$). |
| `initial_bearing(p1, p2)` | Computes clockwise forward azimuth $[0^\circ, 360^\circ)$ from `p1` to `p2`. |
| `cardinal_8(bearing)` | Maps azimuth degrees to 1- or 2-letter compass codes (`N`, `NE`, `E`, `SE`, `S`, `SW`, `W`, `NW`). |
| `project_onto_segment(p, a, b)` | Projects point `p` onto local tangent-plane vector `a -> b`, returning `(along_m, seg_len, perp_m, side)` where `side` (`L`/`R`) is derived via 2D cross product. |
| `apply_parity(dist_m, side)` | Enforces Option A parity: Left (`L`) $\rightarrow$ `ODD`, Right (`R`) $\rightarrow$ `EVEN`. |
| `split_street_and_suffix(raw_name)` | Separates a street name into `(BaseStreetName, StreetDirectionSuffix)` when a trailing `N/S/E/W` suffix is present. |
| `prepare_street_registry(df, custom_city_centers)` | Cleans CSV headers, parses street segments, computes segment lengths, and derives city center centroids and `RefDirFromCityCenter`. |
| `resolve_carriageway(city, raw_street_name, nr_pt, reg)` | Matches each property to the optimal street carriageway using normalized core names, directional suffix penalty (`+2500.0`), and perpendicular proximity. |
| `compute_single_row(...)` | Generates the formatted address string, evaluates composite uniqueness in `existing_keys`, and applies `+2m` parity-preserving offsets on collision. |
| `assign_batch_addresses(...)` | Orchestrates full pipeline execution across the Street Registry, Initial Master Book, and New Batch DataFrame, returning `(reg, populated_master_df, batch_df, updated_master_df)`. |

---

## 7. Programmatic / Headless Batch Execution

Because `geoaddress_engine.py` is independent of Streamlit, municipalities can also run nightly batch jobs directly from Python scripts or cron jobs:

```python
import pandas as pd
from geoaddress_engine import assign_batch_addresses

streets_df = pd.read_csv("Street_References_Master.csv")
master_df = pd.read_csv("address_master.csv")
batch_df = pd.read_csv("New_address_Added.csv")

reg_out, master_out, new_batch_out, updated_master_out = assign_batch_addresses(
    streets_df,
    master_df,
    batch_df,
    walk_threshold_m=5,
    custom_city_centers={"Dhangadhi": "28.7045, 80.5665"}
)

updated_master_out.to_csv("Address_Master_Book_Updated_v1.1.csv", index=False)
```