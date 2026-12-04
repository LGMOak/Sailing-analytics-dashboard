library(tidyverse)
library(httr)
library(jsonlite)
library(lubridate)
library(FITfileR)

# --- SINGLE SOURCE OF TRUTH FOR ALL BOATS ---
# To rename a boat or add a new one, edit ONLY this table.
# Keep "Foiling Viper" above "F16" so "Foiling Viper" matches before "Viper".
BOAT_CONFIG <- tribble(
  ~boat_name,      ~gear_pk,  ~title_regex,               ~is_foiling,
  "F18",           47803256,  "F18|Nacra Evolution",      FALSE,
  "Foiling Viper", 47803877,  "Foiling Viper",            TRUE,
  "F16",           47803874,  "F16|Viper",                FALSE,
  "Nacra 17",      47803253,  "Nacra 17|N17",             FALSE,
  "Nacra 15",      47809370,  "Nacra 15|N15",             FALSE,
  "SL33",          47803258,  "SL33|Excess",              TRUE,
  "B8 Catamaran",  47804161,  "Ballistic|Flight Risk|B8", TRUE,
  "Switch",        NA_real_,  "Switch",                   TRUE
)

BOAT_CLASSES <- c(BOAT_CONFIG$boat_name, "Unknown Boat")

map_gear_pk <- function(pk) {
  BOAT_CONFIG$boat_name[match(as.numeric(pk), BOAT_CONFIG$gear_pk)]
}

infer_from_title <- function(title) {
  map_chr(title, function(t) {
    if (is.na(t)) return(NA_character_)
    hit <- which(str_detect(t, regex(BOAT_CONFIG$title_regex, ignore_case = TRUE)))[1]
    if (is.na(hit)) NA_character_ else BOAT_CONFIG$boat_name[hit]
  })
}

# --- PRE-AGGREGATE LIGHTWEIGHT FLEET SUMMARY FOR FAST OVERVIEW TAB ---
rebuild_fleet_summary <- function(shiny_meta = NULL) {
  if (is.null(shiny_meta)) {
    if (!file.exists("shiny_metadata.rds")) return(NULL)
    shiny_meta <- readRDS("shiny_metadata.rds")
  }
  
  shiny_meta <- shiny_meta %>%
    mutate(
      activity_id = as.character(activity_id),
      boat_name = replace_na(boat_name, "Unknown Boat")
    )
  
  wind_breaks <- c(0, 6, 10, 14, 18, 22, 26, 30)
  wind_labels <- c("0-6 kts", "6-10 kts", "10-14 kts", "14-18 kts", "18-22 kts", "22-26 kts", "26-30 kts")
  
  session_summaries <- map(seq_len(nrow(shiny_meta)), function(idx) {
    act_id <- shiny_meta$activity_id[idx]
    b_name <- shiny_meta$boat_name[idx]
    rds_path <- file.path("processed_data", paste0(act_id, ".rds"))
    if (!file.exists(rds_path)) return(NULL)
    
    df <- readRDS(rds_path) %>%
      mutate(
        tws_gust_knots = ifelse(is.na(tws_gust_knots), tws_knots, tws_gust_knots),
        effective_wind = (tws_knots * 0.65) + (tws_gust_knots * 0.35),
        wind_range = cut(effective_wind, breaks = wind_breaks, labels = wind_labels, include.lowest = TRUE)
      )
    
    up_df <- df %>% filter(sailing_state == "Upwind")
    dn_df <- df %>% filter(sailing_state == "Downwind")
    
    kpi <- tibble(
      activity_id = act_id,
      boat_name = b_name,
      n_rows = nrow(df),
      dist_nm = sum(df$speed_knots * (1 / 3600), na.rm = TRUE),
      max_speed = suppressWarnings(max(df$speed_knots, na.rm = TRUE)),
      up_vmg_95 = if (nrow(up_df) > 0) as.numeric(quantile(up_df$dynamic_vmg, 0.95, na.rm = TRUE)) else NA_real_, dn_vmg_95 = if (nrow(dn_df) > 0) as.numeric(quantile(abs(dn_df$dynamic_vmg), 0.95, na.rm = TRUE)) else NA_real_
    )
    
    # Compact polar points (only valid wind + sailing states)
    polar_pts <- df %>%
      filter(
        sailing_state %in% c("Upwind", "Downwind", "Reaching"),
        speed_knots > 2,
        !is.na(wind_range),
        effective_wind > 3
      ) %>%
      mutate(
        activity_id = act_id,
        boat_name = b_name,
        twa_bin = round(dynamic_twa / 5) * 5
      ) %>%
      filter(twa_bin <= 180) %>%
      select(activity_id, boat_name, wind_range, twa_bin, effective_wind, speed_knots)
    
    # Compact mode points for Target Matrix
    mode_pts <- df %>%
      filter(
        sailing_state %in% c("Upwind", "Downwind"),
        !is.na(wind_range)
      ) %>%
      mutate(
        activity_id = act_id,
        boat_name = b_name,
        abs_vmg = abs(dynamic_vmg)
      ) %>%
      select(activity_id, boat_name, wind_range, sailing_state, effective_wind, dynamic_twa, speed_knots, abs_vmg)
    
    list(kpi = kpi, polar = polar_pts, mode = mode_pts)
  })
  
  session_summaries <- compact(session_summaries)
  if (length(session_summaries) == 0) return(NULL)
  
  fleet_summary <- list(
    kpi = bind_rows(map(session_summaries, "kpi")),
    polar = bind_rows(map(session_summaries, "polar")),
    mode = bind_rows(map(session_summaries, "mode"))
  )
  
  saveRDS(fleet_summary, "fleet_summary.rds", compress = "xz")
  return(fleet_summary)
}

# One-command helper to migrate any historical boat label on disk
rename_boat_class <- function(old_name, new_name) {
  if (file.exists("boat_overrides.csv")) {
    read_csv("boat_overrides.csv", col_types = cols(activity_id = col_character(), boat_name = col_character())) %>%
      mutate(boat_name = if_else(boat_name == old_name, new_name, boat_name)) %>%
      write_csv("boat_overrides.csv")
  }
  if (file.exists("shiny_metadata.rds")) {
    meta <- readRDS("shiny_metadata.rds") %>%
      mutate(
        boat_name = if_else(boat_name == old_name, new_name, boat_name),
        dropdown_label = paste(display_title, "-", boat_name)
      )
    saveRDS(meta, "shiny_metadata.rds")
    rebuild_fleet_summary(meta)
    message(sprintf("Renamed '%s' -> '%s' across %d total sessions.", old_name, new_name, nrow(meta)))
  }
}

calc_bearing <- function(lat1, lon1, lat2, lon2) {
  lat1 <- lat1 * pi / 180; lon1 <- lon1 * pi / 180
  lat2 <- lat2 * pi / 180; lon2 <- lon2 * pi / 180
  dLon <- lon2 - lon1
  y <- sin(dLon) * cos(lat2)
  x <- cos(lat1) * sin(lat2) - sin(lat1) * cos(lat2) * cos(dLon)
  (atan2(y, x) * 180 / pi + 360) %% 360
}

estimate_wind_direction <- function(cogs) {
  if (length(cogs) < 100) return(0)
  d <- density(cogs, from = 0, to = 360, n = 360)
  peaks <- which(diff(sign(diff(d$y))) == -2) + 1
  if (length(peaks) >= 2) {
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
  if (status_code(response) != 200) return(NULL)
  
  api_data <- content(response, as = "parsed", type = "application/json")
  hourly_df <- tibble(
    api_time = ymd_hm(api_data$hourly$time, tz = "UTC"),
    api_wind_speed = as.numeric(api_data$hourly$wind_speed_10m),
    api_wind_dir = as.numeric(api_data$hourly$wind_direction_10m),
    api_wind_gust = as.numeric(api_data$hourly$wind_gusts_10m)
  )
  
  tibble(
    tws_knots = approx(x = hourly_df$api_time, y = hourly_df$api_wind_speed, xout = session_timestamps, rule = 2)$y,
    api_wind_dir = approx(x = hourly_df$api_time, y = hourly_df$api_wind_dir, xout = session_timestamps, rule = 2)$y,
    tws_gust_knots = approx(x = hourly_df$api_time, y = hourly_df$api_wind_gust, xout = session_timestamps, rule = 2)$y
  )
}

# --- SAVE BOAT OVERRIDE & UPDATE SHINY METADATA IN-PLACE ---
save_boat_override <- function(act_id, new_boat) {
  act_id <- as.character(act_id)
  
  overrides <- if (file.exists("boat_overrides.csv")) {
    read_csv("boat_overrides.csv", col_types = cols(activity_id = col_character(), boat_name = col_character()))
  } else {
    tibble(activity_id = character(), boat_name = character())
  }
  
  overrides <- overrides %>%
    filter(activity_id != act_id) %>%
    bind_rows(tibble(activity_id = act_id, boat_name = new_boat)) %>%
    arrange(activity_id)
  
  write_csv(overrides, "boat_overrides.csv")
  
  if (file.exists("shiny_metadata.rds")) {
    shiny_meta <- readRDS("shiny_metadata.rds") %>%
      mutate(
        activity_id = as.character(activity_id),
        boat_name = if_else(activity_id == act_id, new_boat, boat_name),
        dropdown_label = paste(display_title, "-", boat_name)
      )
    saveRDS(shiny_meta, "shiny_metadata.rds")
    
    # Update boat_name in fleet_summary.rds in-place without re-reading RDS files
    if (file.exists("fleet_summary.rds")) {
      fs <- readRDS("fleet_summary.rds")
      fs$kpi <- fs$kpi %>% mutate(boat_name = if_else(activity_id == act_id, new_boat, boat_name))
      fs$polar <- fs$polar %>% mutate(boat_name = if_else(activity_id == act_id, new_boat, boat_name))
      fs$mode <- fs$mode %>% mutate(boat_name = if_else(activity_id == act_id, new_boat, boat_name))
      saveRDS(fs, "fleet_summary.rds", compress = "xz")
    }
    
    return(shiny_meta)
  }
  return(NULL)
}

# --- UNIFIED INCREMENTAL SYNC + PROCESSING PIPELINE ---
run_garmin_sync_and_process <- function(progress_callback = NULL) {
  notify <- function(msg, val = NULL) {
    if (!is.null(progress_callback)) progress_callback(msg, val)
  }
  
  api_key <- Sys.getenv("GARMIN_PERSONAL_API_KEY")
  if (api_key == "") stop("Missing GARMIN_PERSONAL_API_KEY in .Renviron")
  
  dir.create("data", showWarnings = FALSE)
  dir.create("processed_data", showWarnings = FALSE)
  base_url <- "https://personal.connectapi.garmin.com"
  
  notify("Authenticating with Garmin Connect...", 0.1)
  token_res <- POST(
    url = paste0(base_url, "/personalapitoken-service/personal-api/personal-api-key/token"),
    add_headers(Authorization = paste("ApiKey", api_key))
  )
  stop_for_status(token_res)
  
  raw_token <- str_trim(content(token_res, as = "text", encoding = "UTF-8"))
  access_token <- if (str_starts(raw_token, "\\{")) {
    fromJSON(raw_token)$access_token
  } else {
    str_remove_all(raw_token, '^"|"$')
  }
  auth_header <- add_headers(Authorization = paste("Bearer", access_token))
  
  prev_meta <- if (file.exists("shiny_metadata.rds")) {
    readRDS("shiny_metadata.rds") %>% mutate(activity_id = as.character(activity_id))
  } else if (file.exists("metadata_index.rds")) {
    readRDS("metadata_index.rds") %>% mutate(activity_id = as.character(activity_id))
  } else {
    tibble(activity_id = character())
  }
  
  notify("Fetching activity list from Garmin...", 0.25)
  all_activities <- list()
  start_idx <- 0
  batch_limit <- 50
  
  repeat {
    res <- GET(
      url = paste0(base_url, "/activitylist-service/activities/search/activities"),
      auth_header,
      query = list(start = start_idx, limit = batch_limit)
    )
    stop_for_status(res)
    batch <- content(res, as = "text", encoding = "UTF-8") %>% fromJSON(flatten = TRUE)
    if (length(batch) == 0 || nrow(batch) == 0) break
    all_activities[[length(all_activities) + 1]] <- as_tibble(batch)
    if (nrow(batch) < batch_limit) break
    start_idx <- start_idx + batch_limit
  }
  
  activities_df <- bind_rows(all_activities) %>%
    mutate(
      activity_id = as.character(activityId),
      type_key = tolower(as.character(activityType.typeKey))
    ) %>%
    filter(str_detect(type_key, "sail|boat"))
  
  # Gear Lookup (auto-pick newest gear_data*.json)
  gear_lookup <- tibble(activity_id = character(), gear_boat = character())
  gear_files <- sort(list.files(pattern = "^gear_data.*\\.json$"), decreasing = TRUE)
  if (length(gear_files) > 0 && file.exists(gear_files[1])) {
    raw_json <- fromJSON(gear_files[1])
    gear_lookup <- map_dfr(raw_json$gearActivityDTOs, ~ .x[[1]]) %>%
      transmute(
        activity_id = as.character(activityId),
        gear_boat = map_gear_pk(as.numeric(gearPk))
      ) %>%
      filter(!is.na(gear_boat)) %>%
      distinct()
  }
  
  override_lookup <- if (file.exists("boat_overrides.csv")) {
    read_csv("boat_overrides.csv", col_types = cols(activity_id = col_character(), boat_name = col_character())) %>%
      rename(override_boat = boat_name)
  } else {
    tibble(activity_id = character(), override_boat = character())
  }
  
  # Download FIT files ONLY if neither processed_data/<id>.rds nor data/<id>.fit exists
  has_processed <- file.exists(file.path("processed_data", paste0(activities_df$activity_id, ".rds")))
  has_raw_fit <- file.exists(file.path("data", paste0(activities_df$activity_id, ".fit")))
  new_ids <- activities_df$activity_id[!has_processed & !has_raw_fit]
  
  if (length(new_ids) > 0) {
    notify(sprintf("Downloading %d new FIT file(s)...", length(new_ids)), 0.45)
    for (id in new_ids) {
      zip_path <- file.path("data", paste0(id, ".zip"))
      dl_res <- GET(
        url = paste0(base_url, "/download-service/files/activity/", id),
        auth_header,
        write_disk(zip_path, overwrite = TRUE)
      )
      if (status_code(dl_res) == 200) {
        unzipped <- unzip(zip_path, exdir = "data")
        unlink(zip_path)
        fit_file <- unzipped[str_detect(unzipped, "\\.fit$")]
        if (length(fit_file) > 0) {
          file.rename(fit_file[1], file.path("data", paste0(id, ".fit")))
        }
      }
    }
  }
  
  existing_boats <- if ("boat_name" %in% names(prev_meta)) {
    prev_meta %>%
      filter(boat_name != "Unknown Boat") %>%
      select(activity_id, existing_boat = boat_name)
  } else {
    tibble(activity_id = character(), existing_boat = character())
  }
  
  prev_stats <- if ("max_speed_kts" %in% names(prev_meta)) {
    prev_meta %>%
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
  
  unified_df <- activities_df %>%
    left_join(override_lookup, by = "activity_id") %>%
    left_join(gear_lookup, by = "activity_id") %>%
    left_join(existing_boats, by = "activity_id") %>%
    left_join(prev_stats, by = "activity_id") %>%
    mutate(
      file_name = paste0(activity_id, ".fit"),
      rds_path = file.path("processed_data", paste0(activity_id, ".rds")),
      fit_path = file.path("data", file_name),
      rds_exists = file.exists(rds_path),
      fit_exists = file.exists(fit_path),
      display_title = coalesce(activityName, "Free Sail"),
      title_boat = infer_from_title(display_title),
      boat_name = coalesce(override_boat, gear_boat, title_boat, existing_boat),
      session_date = str_sub(startTimeLocal, 1, 10)
    ) %>%
    filter(rds_exists | fit_exists) %>%
    group_by(session_date) %>%
    mutate(
      known_boats = n_distinct(boat_name, na.rm = TRUE),
      day_boat = first(na.omit(boat_name)),
      boat_name = if_else(is.na(boat_name) & known_boats == 1, day_boat, boat_name)
    ) %>%
    ungroup() %>%
    select(-session_date, -known_boats, -day_boat) %>%
    mutate(
      boat_name = replace_na(boat_name, "Unknown Boat"),
      dropdown_label = paste(display_title, "-", boat_name),
      csv_distance = round(as.numeric(distance) / 1852, 2),
      secs = round(as.numeric(duration)),
      trim_start_gmt = ymd_hms(startTimeGMT, tz = "UTC"),
      csv_elapsed_time = sprintf("%02d:%02d:%02d", secs %/% 3600, (secs %% 3600) %/% 60, secs %% 60),
      local_time_str = str_sub(startTimeLocal, 1, 16),
      is_cached = rds_exists & !is.na(prev_date_rec),
      max_speed_kts = ifelse(is_cached, prev_max_speed, NA_real_),
      avg_speed_kts = ifelse(is_cached, prev_avg_speed, NA_real_),
      total_time_mins = ifelse(is_cached, prev_total_mins, NA_real_),
      primary_wind_dir = ifelse(is_cached, prev_wind_dir, NA_real_),
      date_recorded = if_else(is_cached, prev_date_rec, as.POSIXct(NA)),
      processed_successfully = is_cached
    )
  
  to_process_idx <- which(!unified_df$is_cached)
  new_fit_count <- sum(!unified_df$rds_exists)
  
  if (length(to_process_idx) > 0) {
    for (step_num in seq_along(to_process_idx)) {
      i <- to_process_idx[step_num]
      act_id <- unified_df$activity_id[i]
      rds_path <- unified_df$rds_path[i]
      fit_path <- unified_df$fit_path[i]
      
      tryCatch({
        if (file.exists(rds_path)) {
          session_data <- readRDS(rds_path)
          est_wind <- if ("leg_wind_dir" %in% names(session_data)) {
            median(session_data$leg_wind_dir, na.rm = TRUE)
          } else {
            estimate_wind_direction(session_data$cog)
          }
        } else {
          notify(sprintf("Processing new session %d of %d (%s)...", step_num, length(to_process_idx), act_id), 0.65)
          raw_data <- readFitFile(fit_path)
          if (!"record" %in% listMessageTypes(raw_data)) stop("No records")
          combined_records <- bind_rows(records(raw_data))
          
          start_gun_time <- as.POSIXct(NA)
          if ("lap" %in% listMessageTypes(raw_data)) {
            tryCatch({
              lap_records <- bind_rows(laps(raw_data))
              if (nrow(lap_records) > 0 && "timestamp" %in% names(lap_records)) {
                start_gun_time <- lap_records$timestamp[1]
              }
            }, error = function(e) {})
          }
          
          speed_col <- if ("enhanced_speed" %in% names(combined_records)) "enhanced_speed" else "speed"
          
          session_data <- combined_records %>%
            rename(raw_speed = all_of(speed_col)) %>%
            select(any_of(c("timestamp", "position_lat", "position_long", "raw_speed", "heart_rate"))) %>%
            filter(!is.na(raw_speed), !is.na(position_lat)) %>%
            mutate(speed_knots = raw_speed * 1.94384)
          
          t_trim_start <- unified_df$trim_start_gmt[i]
          t_trim_end <- t_trim_start + seconds(unified_df$secs[i])
          if (!is.na(t_trim_start) && !is.na(t_trim_end)) {
            session_data <- session_data %>% filter(timestamp >= t_trim_start, timestamp <= t_trim_end)
          }
          if (!"heart_rate" %in% names(session_data)) session_data$heart_rate <- NA_real_
          if (nrow(session_data) < 100) stop("Insufficient data points")
          
          session_data <- session_data %>%
            arrange(timestamp) %>%
            mutate(cog = calc_bearing(lag(position_lat), lag(position_long), position_lat, position_long)) %>%
            filter(!is.na(cog))
          
          weather_data <- fetch_open_meteo(
            mean(session_data$position_lat, na.rm = TRUE),
            mean(session_data$position_long, na.rm = TRUE),
            min(session_data$timestamp),
            max(session_data$timestamp),
            session_data$timestamp
          )
          
          if (!is.null(weather_data)) {
            session_data <- bind_cols(session_data, weather_data)
          } else {
            session_data <- session_data %>% mutate(tws_knots = NA_real_, api_wind_dir = NA_real_, tws_gust_knots = NA_real_)
          }
          
          est_wind <- estimate_wind_direction(session_data$cog)
          if (!all(is.na(session_data$api_wind_dir))) {
            mean_api_dir <- mean(session_data$api_wind_dir, na.rm = TRUE)
            angle_diff <- abs(est_wind - mean_api_dir)
            angle_diff <- ifelse(angle_diff > 180, 360 - angle_diff, angle_diff)
            if (angle_diff > 45) est_wind <- mean_api_dir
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
          
          session_data <- session_data %>%
            mutate(
              is_new_leg = ifelse(sailing_state == "Mark Rounding" & lag(sailing_state) != "Mark Rounding", 1, 0),
              is_new_leg = replace_na(is_new_leg, 0),
              leg_id = cumsum(is_new_leg) + 1
            )
          
          leg_wind_data <- session_data %>%
            filter(base_leg == "Upwind" & sailing_state != "Mark Rounding") %>%
            group_by(leg_id) %>%
            summarise(leg_wind_dir = estimate_wind_direction(cog), .groups = 'drop') %>%
            mutate(leg_wind_dir = ifelse(leg_wind_dir == 0, est_wind, leg_wind_dir))
          
          session_data <- session_data %>%
            left_join(leg_wind_data, by = "leg_id") %>%
            fill(leg_wind_dir, .direction = "downup") %>%
            mutate(
              dynamic_angle = abs(cog - leg_wind_dir),
              dynamic_twa = ifelse(dynamic_angle > 180, 360 - dynamic_angle, dynamic_angle),
              dynamic_vmg = speed_knots * cos(dynamic_twa * pi / 180)
            )
          
          saveRDS(session_data, rds_path)
        }
        
        race_only_data <- session_data %>% filter(sailing_state != "Pre-Start")
        if (nrow(race_only_data) == 0) race_only_data <- session_data
        
        unified_df$max_speed_kts[i] <- max(race_only_data$speed_knots, na.rm = TRUE)
        unified_df$avg_speed_kts[i] <- mean(race_only_data$speed_knots, na.rm = TRUE)
        unified_df$total_time_mins[i] <- round(nrow(race_only_data) / 60, 1)
        unified_df$primary_wind_dir[i] <- round(est_wind, 0)
        unified_df$date_recorded[i] <- session_data$timestamp[1]
        unified_df$processed_successfully[i] <- TRUE
      }, error = function(e) {})
    }
  }
  
  shiny_metadata <- unified_df %>%
    filter(processed_successfully == TRUE) %>%
    mutate(date_str = format(date_recorded, "%Y-%m-%d")) %>%
    select(
      activity_id, file_name, boat_name, display_title, dropdown_label,
      csv_distance, csv_elapsed_time, local_time_str, secs, trim_start_gmt,
      max_speed_kts, avg_speed_kts, total_time_mins, primary_wind_dir,
      date_recorded, date_str
    ) %>%
    arrange(desc(date_recorded))
  
  if (nrow(shiny_metadata) == 0 && nrow(prev_meta) > 0) {
    stop("Sync aborted before saving: 0 valid sessions matched. Existing shiny_metadata.rds preserved.")
  }
  
  saveRDS(shiny_metadata, "shiny_metadata.rds")
  notify("Building fleet summary cache...", 0.9)
  rebuild_fleet_summary(shiny_metadata)
  notify("Sync complete!", 1.0)
  return(list(metadata = shiny_metadata, new_processed = new_fit_count))
}