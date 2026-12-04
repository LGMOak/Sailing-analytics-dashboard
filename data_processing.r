library(FITfileR)
library(tidyverse)
library(httr)

# 1. --- LOAD METADATA & PREPARE DIRECTORIES ---
metadata_index <- readRDS("metadata_index.rds")
dir.create("processed_data", showWarnings = FALSE)

# Load previously processed metadata if available so we can skip finished files
prev_shiny_meta <- if (file.exists("shiny_metadata.rds")) {
  readRDS("shiny_metadata.rds") %>%
    mutate(activity_id = as.character(activity_id)) %>%
    select(
      activity_id,
      prev_max_speed = max_speed_kts,
      prev_avg_speed = avg_speed_kts,
      prev_total_mins = total_time_mins,
      prev_wind_dir = primary_wind_dir,
      prev_date_rec = date_recorded
    )
} else {
  tibble(
    activity_id = character(),
    prev_max_speed = numeric(),
    prev_avg_speed = numeric(),
    prev_total_mins = numeric(),
    prev_wind_dir = numeric(),
    prev_date_rec = as.POSIXct(character())
  )
}

# 2. --- HELPER FUNCTIONS ---
calc_bearing <- function(lat1, lon1, lat2, lon2) {
  lat1 <- lat1 * pi / 180; lon1 <- lon1 * pi / 180
  lat2 <- lat2 * pi / 180; lon2 <- lon2 * pi / 180
  dLon <- lon2 - lon1
  y <- sin(dLon) * cos(lat2)
  x <- cos(lat1) * sin(lat2) - sin(lat1) * cos(lat2) * cos(dLon)
  bearing <- (atan2(y, x) * 180 / pi + 360) %% 360
  return(bearing)
}

estimate_wind_direction <- function(cogs) {
  if(length(cogs) < 100) return(0) 
  d <- density(cogs, from = 0, to = 360, n = 360)
  peaks <- which(diff(sign(diff(d$y))) == -2) + 1
  if(length(peaks) >= 2) {
    top_peaks <- peaks[order(d$y[peaks], decreasing = TRUE)][1:2]
    a1 <- d$x[top_peaks[1]] * pi / 180
    a2 <- d$x[top_peaks[2]] * pi / 180
    x <- cos(a1) + cos(a2)
    y <- sin(a1) + sin(a2)
    return((atan2(y, x) * 180 / pi) %% 360)
  } else {
    return(0)
  }
}

fetch_open_meteo <- function(lat, lon, start_time, end_time, session_timestamps) {
  start_date <- as.Date(start_time) - 1
  end_date <- as.Date(end_time) + 1
  
  url <- sprintf(
    "https://archive-api.open-meteo.com/v1/archive?latitude=%f&longitude=%f&start_date=%s&end_date=%s&hourly=wind_speed_10m,wind_direction_10m,wind_gusts_10m&wind_speed_unit=kn",
    lat, lon, start_date, end_date
  )
  
  response <- GET(url)
  
  if (status_code(response) != 200) {
    cat("\nAPI FAILED. Raw Server Message:\n")
    print(content(response, as = "text"))
    cat("----------------------\n")
    return(NULL)
  }
  
  api_data <- content(response, as = "parsed", type = "application/json")
  
  hourly_df <- tibble(
    api_time = ymd_hm(api_data$hourly$time, tz = "UTC"),
    api_wind_speed = as.numeric(api_data$hourly$wind_speed_10m),
    api_wind_dir = as.numeric(api_data$hourly$wind_direction_10m),
    api_wind_gust = as.numeric(api_data$hourly$wind_gusts_10m)
  )
  
  interp_speed <- approx(x = hourly_df$api_time, y = hourly_df$api_wind_speed, xout = session_timestamps, rule = 2)$y
  interp_dir <- approx(x = hourly_df$api_time, y = hourly_df$api_wind_dir, xout = session_timestamps, rule = 2)$y
  interp_gust <- approx(x = hourly_df$api_time, y = hourly_df$api_wind_gust, xout = session_timestamps, rule = 2)$y
  
  return(tibble(
    tws_knots = interp_speed,
    api_wind_dir = interp_dir,
    tws_gust_knots = interp_gust
  ))
}

# 3. --- INITIALIZE METADATA & PRE-FILL CACHED SESSIONS ---
metadata_index <- metadata_index %>%
  mutate(activity_id = as.character(activity_id)) %>%
  left_join(prev_shiny_meta, by = "activity_id") %>%
  mutate(
    rds_exists = file.exists(paste0("processed_data/", activity_id, ".rds")),
    is_cached = rds_exists & !is.na(prev_date_rec),
    max_speed_kts = ifelse(is_cached, prev_max_speed, NA_real_),
    avg_speed_kts = ifelse(is_cached, prev_avg_speed, NA_real_),
    total_time_mins = ifelse(is_cached, prev_total_mins, NA_real_),
    primary_wind_dir = ifelse(is_cached, prev_wind_dir, NA_real_),
    date_recorded = if_else(is_cached, prev_date_rec, as.POSIXct(NA)),
    processed_successfully = is_cached
  ) %>%
  select(-starts_with("prev_"), -rds_exists)

to_process_idx <- which(!metadata_index$is_cached)
cat(sprintf(
  "Found %d total activities (%d cached, %d new to process).\n",
  nrow(metadata_index),
  sum(metadata_index$is_cached),
  length(to_process_idx)
))

# 4. --- MAIN BATCH LOOP (ONLY UNPROCESSED FILES) ---
for (step_num in seq_along(to_process_idx)) {
  i <- to_process_idx[step_num]
  act_id <- metadata_index$activity_id[i]
  file_name <- metadata_index$file_name[i]
  file_path <- paste0("data/", file_name)
  
  cat(sprintf("\rProcessing new session %d of %d: %s", step_num, length(to_process_idx), act_id))
  flush.console()
  
  tryCatch({
    # A. Parse FIT File safely
    raw_data <- readFitFile(file_path)
    
    if (!"record" %in% listMessageTypes(raw_data)) {
      stop("Skipping: No telemetry records found.")
    }
    
    combined_records <- bind_rows(records(raw_data))
    
    # Extract Lap Data to find the Start Gun
    start_gun_time <- as.POSIXct(NA)
    if ("lap" %in% listMessageTypes(raw_data)) {
      tryCatch({
        lap_records <- bind_rows(laps(raw_data))
        if (nrow(lap_records) > 0 && "timestamp" %in% names(lap_records)) {
          start_gun_time <- lap_records$timestamp[1]
        }
      }, error = function(e) { cat(" (No lap data found) ") })
    }
    
    speed_col <- if ("enhanced_speed" %in% names(combined_records)) {
      "enhanced_speed"
    } else if ("speed" %in% names(combined_records)) {
      "speed"
    } else {
      stop("Skipping: No speed column.")
    }
    
    # B. Filter & Clean Telemetry
    session_data <- combined_records %>%
      rename(raw_speed = all_of(speed_col)) %>%
      select(any_of(c("timestamp", "position_lat", "position_long", "raw_speed", "heart_rate"))) %>%
      filter(!is.na(raw_speed), !is.na(position_lat)) %>%
      mutate(speed_knots = raw_speed * 1.94384)
    
    t_trim_start <- metadata_index$trim_start_gmt[i]
    t_trim_end <- t_trim_start + seconds(metadata_index$secs[i])
    
    if (!is.na(t_trim_start) && !is.na(t_trim_end)) {
      session_data <- session_data %>%
        filter(timestamp >= t_trim_start, timestamp <= t_trim_end)
    }
    
    if (!"heart_rate" %in% names(session_data)) {
      session_data$heart_rate <- NA_real_
    }
    
    if(nrow(session_data) < 100) {
      stop("Skipping: Insufficient data points.")
    }
    
    # C. Calculate Course Over Ground (COG)
    session_data <- session_data %>%
      arrange(timestamp) %>%
      mutate(
        cog = calc_bearing(lag(position_lat), lag(position_long), position_lat, position_long)
      ) %>%
      filter(!is.na(cog))
    
    # Fetch Historical True Wind Data
    mean_lat <- mean(session_data$position_lat, na.rm = TRUE)
    mean_lon <- mean(session_data$position_long, na.rm = TRUE)
    t_start <- min(session_data$timestamp)
    t_end <- max(session_data$timestamp)
    weather_data <- fetch_open_meteo(mean_lat, mean_lon, t_start, t_end, session_data$timestamp)
    
    if (!is.null(weather_data)) {
      session_data <- bind_cols(session_data, weather_data)
    } else {
      session_data <- session_data %>% mutate(tws_knots = NA_real_, api_wind_dir = NA_real_, tws_gust_knots = NA_real_)
    }
    
    # D. Base Wind Estimation & Initial Legs
    est_wind <- estimate_wind_direction(session_data$cog)
    
    if (!all(is.na(session_data$api_wind_dir))) {
      mean_api_dir <- mean(session_data$api_wind_dir, na.rm = TRUE)
      angle_diff <- abs(est_wind - mean_api_dir)
      angle_diff <- ifelse(angle_diff > 180, 360 - angle_diff, angle_diff)
      if (angle_diff > 45) {
        est_wind <- mean_api_dir
      }
    }
    
    session_data <- session_data %>%
      mutate(
        angle_to_wind = abs(cog - est_wind),
        twa = ifelse(angle_to_wind > 180, 360 - angle_to_wind, angle_to_wind),
        base_leg = case_when(
          twa <= 75 ~ "Upwind",
          twa > 75 & twa < 120 ~ "Reaching",
          twa >= 120 ~ "Downwind"
        )
      )
    
    # E. Centered State Machine Classification (Dual-Window)
    half_window <- 4
    macro_window <- 20
    
    session_data <- session_data %>%
      mutate(
        past_cog = lag(cog, half_window),
        future_cog = lead(cog, half_window),
        raw_diff = abs(future_cog - past_cog),
        heading_change = ifelse(raw_diff > 180, 360 - raw_diff, raw_diff),
        is_turning = ifelse(heading_change > 60 & speed_knots > 1.5, TRUE, FALSE),
        micro_past_leg = lag(base_leg, half_window + 2),
        micro_future_leg = lead(base_leg, half_window + 2),
        macro_past_leg = lag(base_leg, macro_window),
        macro_future_leg = lead(base_leg, macro_window),
        sailing_state = case_when(
          is_turning == TRUE & macro_past_leg == "Upwind" & macro_future_leg == "Downwind" ~ "Mark Rounding",
          is_turning == TRUE & macro_past_leg == "Downwind" & macro_future_leg == "Upwind" ~ "Mark Rounding",
          is_turning == TRUE & micro_past_leg == "Upwind" & micro_future_leg == "Upwind" ~ "Tacking",
          is_turning == TRUE & micro_past_leg %in% c("Downwind", "Reaching") & micro_future_leg %in% c("Downwind", "Reaching") ~ "Gybing",
          TRUE ~ base_leg
        )
      ) %>%
      mutate(sailing_state = coalesce(sailing_state, base_leg)) %>%
      mutate(sailing_state = ifelse(!is.na(start_gun_time) & timestamp <= start_gun_time, "Pre-Start", sailing_state))
    
    # F. Two-Pass Dynamic Wind Direction per Upwind Leg
    session_data <- session_data %>%
      mutate(
        is_new_leg = ifelse(sailing_state == "Mark Rounding" & lag(sailing_state) != "Mark Rounding", 1, 0),
        is_new_leg = replace_na(is_new_leg, 0),
        leg_id = cumsum(is_new_leg) + 1
      )
    
    leg_wind_data <- session_data %>%
      filter(base_leg == "Upwind" & sailing_state != "Mark Rounding") %>%
      group_by(leg_id) %>%
      summarise(
        leg_wind_dir = estimate_wind_direction(cog),
        .groups = 'drop'
      ) %>%
      mutate(leg_wind_dir = ifelse(leg_wind_dir == 0, est_wind, leg_wind_dir))
    
    session_data <- session_data %>%
      left_join(leg_wind_data, by = "leg_id") %>%
      fill(leg_wind_dir, .direction = "downup") %>%
      mutate(
        dynamic_angle = abs(cog - leg_wind_dir),
        dynamic_twa = ifelse(dynamic_angle > 180, 360 - dynamic_angle, dynamic_angle),
        dynamic_vmg = speed_knots * cos(dynamic_twa * pi / 180)
      )
    
    # G. Store Session Telemetry
    saveRDS(session_data, paste0("processed_data/", act_id, ".rds"))
    
    # H. Store Session Metrics in Metadata
    race_only_data <- session_data %>% filter(sailing_state != "Pre-Start")
    if (nrow(race_only_data) == 0) {
      race_only_data <- session_data
    }
    
    metadata_index$max_speed_kts[i] <- max(race_only_data$speed_knots, na.rm = TRUE)
    metadata_index$avg_speed_kts[i] <- mean(race_only_data$speed_knots, na.rm = TRUE)
    metadata_index$total_time_mins[i] <- round(nrow(race_only_data) / 60, 1)
    metadata_index$primary_wind_dir[i] <- round(est_wind, 0)
    metadata_index$date_recorded[i] <- session_data$timestamp[1]
    metadata_index$processed_successfully[i] <- TRUE
    
  }, error = function(e) {
    cat("\n  -> Skipping", act_id, ":", e$message, "\n")
  })
}

# 5. --- SAVE FINAL SHINY METADATA ---
cat("\n\nProcessing Complete!\n")

shiny_metadata <- metadata_index %>%
  select(-is_cached) %>%
  filter(processed_successfully == TRUE) %>%
  mutate(
    date_str = format(date_recorded, "%Y-%m-%d")
  ) %>%
  arrange(desc(date_recorded))

saveRDS(shiny_metadata, "shiny_metadata.rds")
print(paste("Successfully indexed", nrow(shiny_metadata), "total sessions."))