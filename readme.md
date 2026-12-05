# Nepal Universal Reference-Anchored Geo-Addressing System (`nepal_street_mapping`)

> **A deterministic, open-source digital addressing standard and batch registry engine built for Nepal's urban corridors, dense off-street *gallis*, divided highways, and rural settlements.**

---

## Introduction

Across Nepal's rapidly growing municipalities (*Palikas*) and rural settlements (*Gaunpalikas*), the absence of standardized house numbers creates daily bottlenecks for emergency responders (ambulances, fire brigades), e-commerce logistics, postal delivery, utility billing, and municipal governance. Traditional sequential house numbering breaks down in Nepal due to infill construction, irregular lane networks, and unmapped rural trails.

**`nepal_street_mapping`** solves this with a **Reference-Anchored Geo-Addressing Standard (v1.1 — Option A)**. Instead of arbitrary lot numbers, every property address is mathematically derived from its GPS coordinates relative to a known local landmark, intersection, or directed street vector—ensuring any citizen, courier, or navigation engine can locate a doorstep using simple distance and direction cues.

### Key Highlights
* **Three-Tier Relational Registry:** Separates the **Start-to-End Street Registry** (`Street_References_Master.csv`), **Address Master Book** (`address_master.csv`), and **Batch Ingestion Engine** (`New_address_Added.csv`) for clean municipal scaling.
* **Option A Carriageway Parity:** Measures metric distance along directed street vectors (`Start -> End`), assigning **ODD** numbers (`1, 3, 5...`) to the **Left (`L`)** side of traffic flow and **EVEN** numbers (`2, 4, 6...`) to the **Right (`R`)** side—while supporting optional directional suffixes (`N`, `S`, `E`, `W`) on divided highways.
* **Off-Street Alley Combo Addressing (`[Road_m]-[Walk_m][L/R]`):** Links interior homes inside narrow pedestrian lanes to their nearest motorable road drop-off point (e.g., `431-26L Bag Bazaar Rd, Kathmandu`).
* **Rural & Mountain Proximity Mode (`[Dist_m]-[PropDir]-[RefCityDir]`):** Anchors unmapped villages to central landmarks with automatic 1- or 2-letter compass bearings from both the city center and the reference node (e.g., `117-N-C Lumle village, Lumle`).
* **Collision-Free Batch Deduplication (`+2m` Step Offset):** Automatically checks incoming batch surveys against the Master Book and applies parity-preserving `+2m` offsets so every property address remains strictly unique within its municipality.
* **Dual Deployment Stacks:** Available as both a **Python / Streamlit** application (`GeoAddressV1.1/`) and an **R Shiny** interactive GIS application (`GeoAddress_RShiny_V1.1/`).

---

## Repository Structure

```text
nepal_street_mapping/
├── README.md                                          # Project introduction & setup guide
├── documentations/                                    # Technical specifications & data dictionaries
│   ├── nepal_geo_addressing_details.md                # Data dictionary & worked examples
│   └── Nepal_Universal_GeoAddress_Project_Documentation
├── GeoAddress_RShiny_V1.1/                            # R Shiny interactive app & Leaflet GIS map
│   ├── app.R
│   ├── documentation.md
│   ├── Street_References_Master.csv
│   ├── address_master.csv
│   └── New_address_Added.csv
├── GeoAddressV1.1/                                    # Python/Streamlit v1.1 modular engine & UI
│   ├── geoaddress_app.py
│   ├── geoaddress_engine.py
│   └── documentation.md
├── GeoAddressV1.0/                                    # Legacy v1.0 prototype
│   └── app.py
└── testfiles/                                         # Sample datasets (Dhangadhi, Kathmandu, Bharatpur, Lumle, Namche)
    ├── Street_References_Master.csv
    ├── address_master.csv
    └── New_address_Added.csv
```

---

## How the Addressing Standard Works (v1.1 — Option A)

| Addressing Mode | Address Format Example | How to Read It |
| :--- | :--- | :--- |
| **1. Urban Street Corridor** | `49 Airport Marg E, Dhangadhi (Start: H14&AirportMarg -> End: Airport Gate)` | Start at `H14&AirportMarg` and travel **49 m** along the eastbound carriageway (`Airport Marg E`); the building sits directly on the **Left (ODD)** side. |
| **2. Off-Street Alley Combo** | `431-26L Bag Bazaar Rd, Kathmandu (Start: Ramshah Path & Bag Bazar & Dillibazaar -> End: RatnaParrk&BagBazaar&DurbarMarg)` | Travel **431 m** along `Bag Bazaar Rd` on the **Left (ODD)** side to the motorable alley mouth, then walk **26 m** into the lane on the **Left (`26L`)**. |
| **3. Rural / Landmark Proximity** | `117-N-C Lumle village, Lumle (Ref: Lumle center)` | Go to `Lumle center` (located at the **Center (`C`)** of Lumle), then travel **117 m** due **North (`N`)** into `Lumle village`. |

---

## Quick Start

### Option 1: Run the Python / Streamlit App (`GeoAddressV1.1`)

1. **Install dependencies:**
   ```bash
   pip install streamlit pandas
   ```
2. **Launch the application:**
   ```bash
   cd GeoAddressV1.1
   streamlit run geoaddress_app.py
   ```
3. **Upload sample files:** Load `Street_References_Master.csv`, `address_master.csv`, and `New_address_Added.csv` from `testfiles/` in the browser UI (`http://localhost:8501`).

---

### Option 2: Run the R Shiny App (`GeoAddress_RShiny_V1.1`)

1. **Install required R packages:**
   ```r
   install.packages(c("shiny", "bslib", "DT", "leaflet", "dplyr", "stringr"))
   ```
2. **Launch the application in R or RStudio:**
   ```r
   setwd("GeoAddress_RShiny_V1.1")
   shiny::runApp()
   ```
   *(The Shiny app automatically loads the bundled CSVs in `GeoAddress_RShiny_V1.1/` on startup and renders an interactive Leaflet map using API-free OpenStreetMap, CartoDB, and Esri tiles.)*

---

## Publishing to Mapping Platforms (Google Maps & OpenStreetMap)

Once a municipality validates its updated Master Address Book:
1. **Google Maps Content Partners (`contentpartners.maps.google.com`):** Local governments can register as authoritative data partners to submit newly named street vectors (GeoJSON/Shapefile) followed by building address points (CSV/GeoJSON) for native search and turn-by-turn navigation.
2. **OpenStreetMap (OSM):** Municipal GIS teams can tag streets (`highway=*`, `name=*`) and building entrances (`addr:housenumber=*`, `addr:street=*`, `addr:city=*`) for open-source routing and local delivery apps.

---

## Documentation

* **Project Overview & Data Dictionary:** `documentations/nepal_geo_addressing_details.md`
* **Python / Streamlit v1.1 Guide:** `GeoAddressV1.1/documentation.md`
* **R Shiny v1.1 Guide:** `GeoAddress_RShiny_V1.1/documentation.md`

---

## License & Contributions

Contributions from municipal GIS engineers, urban planners, and open-data developers in Nepal are welcome. Please open an issue or submit a pull request to propose new municipal test datasets, street geometry snapping improvements, or localization features.