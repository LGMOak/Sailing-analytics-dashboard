# High-Performance Sailing Analytics

An interactive R Shiny telemetry and performance analytics dashboard for high-performance catamaran and hydrofoiling sailing. Built for data from Garmin Connect `.fit` files, pair sessions with historical wind reanalysis, and extract empirical polar curves, target speed/VMG matrices, and manoeuvre-segmented race replays without requiring fragile onboard boat instrumentation.

---

## Features

* **Incremental Garmin Connect & Weather Pipeline (`pipeline_helpers.r`):**
  * Authenticates via the Garmin Connect Personal API to fetch new sailing activities and `.fit` files incrementally.
  * Interpolates hourly 10m sustained wind, gusts, and wind direction from the Open-Meteo Historical Weather API onto GPS timestamps.
  * Automatically classifies boat classes via Garmin gear IDs, activity title regex matching, single-day session inference, and persistent manual overrides (`boat_overrides.csv`).
* **Class Statistical Overview:**
  * **Single-Class Mode:** Generates empirical 95th-percentile polar diagrams (`coord_polar` with LOESS smoothing across wind bands) and 85th-percentile Upwind/Downwind target matrices (Target Angle, Target Speed, Target VMG).
  * **Cross-Class Comparison Mode (`All Classes`):** Compares 85th-percentile VMG and boat speed envelopes across wind speeds (0.5-knot bins, multi-session filtered) with interactive class toggles and a full-fleet benchmark summary table.
* **Interactive Race Replay & Manoeuvre Segmentation:**
  * Rotates GPS tracks into the wind frame (`0°` wind at top) with live playback of boat speed, dynamic VMG, heading, and wind conditions.
  * Uses a dual-window heading state machine to classify `Pre-Start`, `Upwind`, `Reaching`, `Downwind`, `Tacking`, `Gybing`, and `Mark Rounding` states.
  * Estimates dynamic per-leg true wind direction by bisecting upwind tack headings, alongside elapsed-time speed, wind/gust, heart-rate timelines, and speed density profiles.

---

## Project Structure

```text
.
├── app.R                 # Shiny UI and reactive server logic (with bindCache acceleration)
├── pipeline_helpers.r    # Garmin API sync, Open-Meteo fetch, state machine, and fleet_summary builder
├── boat_overrides.csv    # Optional persistent mapping of activity_id -> boat_name
├── .gitignore            # Excludes .Renviron secrets, raw .fit files, and generated .rds caches
└── README.md
```

---

## Setup & Local Usage

### 1. Prerequisites
Install the required R packages:
```r
install.packages(c("shiny", "tidyverse", "httr", "jsonlite", "lubridate", "remotes"))
remotes::install_github("grimbough/FITfileR")
```

### 2. Configure API Credentials
Create a `.Renviron` file in the project root containing your Garmin Personal API key (never commit this file):
```text
GARMIN_PERSONAL_API_KEY=your_garmin_personal_api_key_here
```
Restart R so the environment variable is loaded.

### 3. Sync Data & Launch
Run the pipeline once from R to download your sailing `.fit` files and build `shiny_metadata.rds` and `fleet_summary.rds`:
```r
source("pipeline_helpers.r")
run_garmin_sync_and_process()
```

Launch the dashboard locally:
```r
shiny::runApp()
```

---

## Screenshots

*(Add PNG screenshots of the Class Statistical Overview, Cross-Class Envelope, and Race Replay tabs in a `docs/` folder and update the image paths below)*

![Class Overview](docs/class_overview.png)
![Cross-Class Comparison](docs/cross_class_envelope.png)
![Race Replay](docs/race_replay.png)