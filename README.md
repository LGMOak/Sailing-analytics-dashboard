# High-Performance Sailing Analytics

An interactive R Shiny dashboard and automated telemetry pipeline for analyzing high-performance catamaran and hydrofoiling sailing sessions from Garmin Connect `.fit` recordings.

## Features

* **Automated Garmin Connect Sync:** Incrementally fetches new sailing activities, downloads raw `.fit` telemetry, maps sessions to boat classes via Garmin gear profiles, title rules, and manual overrides (`boat_overrides.csv`), and enriches 1 Hz GPS tracks with historical hourly wind and gust data from the Open-Meteo Archive API.
* **Two-Pass Implicit Wind & State Detection:** Segments sessions into `Pre-Start`, `Upwind`, `Downwind`, `Reaching`, `Tacking`, `Gybing`, and `Mark Rounding` states using dual-window heading-change kinematics, then solves for dynamic leg-by-leg true wind direction by bisecting port and starboard tack headings.
* **Class Statistical Overview:**
  * **Single-Class View:** Displays total hours, distance, peak speed, median session-peak upwind/downwind VMG, a 95th-percentile empirical polar diagram, and an 85th-percentile target matrix across wind bands.
  * **Cross-Class Comparison (`All Classes`):** Plots continuous 0.5-knot wind-binned 85th-percentile VMG and boat speed envelopes with interactive class toggles alongside a full fleet benchmark table.
* **Interactive Race Replay:** Synchronized elapsed-time (`00:00`) playback of wind-aligned GPS tracks, live speed/VMG/heading readouts, leg/maneuver breakdowns, speed density distributions, wind/gust history, and heart rate telemetry.

## Project Structure

```text
├── app.R                 # Shiny UI and reactive server logic
├── pipeline_helpers.r    # Garmin API sync, Open-Meteo fetch, state classifier & cache builder
├── boat_overrides.csv    # Optional manual activity_id -> boat_name overrides
├── .Renviron.example     # Environment variable template
└── .gitignore            # Excludes secrets (.Renviron) and local telemetry archives