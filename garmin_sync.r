library(tidyverse)
library(httr)
library(jsonlite)
library(lubridate)

api_key <- Sys.getenv("GARMIN_PERSONAL_API_KEY")
if (api_key == "") stop("Missing GARMIN_PERSONAL_API_KEY in .Renviron")

dir.create("data", showWarnings = FALSE)
base_url <- "https://personal.connectapi.garmin.com"

# 1. Exchange Personal API Key for a 24-hour Bearer Token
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

# 2. Load Existing Metadata Index
existing_meta <- if (file.exists("metadata_index.rds")) {
  readRDS("metadata_index.rds") %>% mutate(activity_id = as.character(activity_id))
} else {
  tibble()
}

# 3. Paginate Through Activity List
all_activities <- list()
start_idx <- 0
batch_limit <- 50

repeat {
  cat(sprintf("\rFetching activities %d to %d...", start_idx + 1, start_idx + batch_limit))
  flush.console()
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
cat("\n")

# Filter strictly to Sailing activities (lowercase to match tolower())
activities_df <- bind_rows(all_activities) %>%
  mutate(
    activity_id = as.character(activityId),
    type_key = tolower(as.character(activityType.typeKey))
  ) %>%
  filter(str_detect(type_key, "sail|boat"))

# 4. Boat Class Lookup (gear_data.json + optional boat_overrides.csv + detail API)
map_gear_pk <- function(pk) {
  case_when(
    pk == 47803258 ~ "SL33",
    pk == 47804161 ~ "B8 Catamaran",
    pk == 47803256 ~ "F18",
    pk == 47803253 ~ "Nacra 17",
    pk == 47803874 ~ "F16",
    pk == 47803877 ~ "Foiling Viper",
    pk == 47809370 ~ "Nacra 15",
    TRUE ~ NA_character_
  )
}

gear_lookup <- tibble(activity_id = character(), gear_boat = character())
gear_file <- "gear_data.json"
if (file.exists(gear_file)) {
  raw_json <- fromJSON(gear_file)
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

infer_from_title <- function(title) {
  case_when(
    str_detect(title, regex("SL33|Excess", ignore_case = TRUE)) ~ "SL33",
    str_detect(title, regex("Ballistic|Flight Risk|B8", ignore_case = TRUE)) ~ "Custom Foiling",
    str_detect(title, regex("Nacra 17|N17", ignore_case = TRUE)) ~ "Nacra 17 Mk1",
    str_detect(title, regex("Nacra 15|N15", ignore_case = TRUE)) ~ "Nacra 15",
    str_detect(title, regex("F18|Nacra Evolution", ignore_case = TRUE)) ~ "F18",
    str_detect(title, regex("Foiling Viper", ignore_case = TRUE)) ~ "Foiling Viper",
    str_detect(title, regex("F16|Viper", ignore_case = TRUE)) ~ "F16",
    str_detect(title, regex("Switch", ignore_case = TRUE)) ~ "Switch",
    TRUE ~ NA_character_
  )
}

# 5. Download Missing FIT Files
new_ids <- setdiff(activities_df$activity_id, existing_meta$activity_id)
cat(sprintf("Found %d total sailing activities; %d new to download.\n", nrow(activities_df), length(new_ids)))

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

# 6. Rebuild Unified Metadata Index & Probe Detail Endpoint for Unresolved Gear
existing_boats <- if ("boat_name" %in% names(existing_meta)) {
  existing_meta %>%
    filter(boat_name != "Unknown Boat") %>%
    select(activity_id, existing_boat = boat_name)
} else {
  tibble(activity_id = character(), existing_boat = character())
}

updated_index <- activities_df %>%
  left_join(override_lookup, by = "activity_id") %>%
  left_join(gear_lookup, by = "activity_id") %>%
  left_join(existing_boats, by = "activity_id") %>%
  mutate(
    file_name = paste0(activity_id, ".fit"),
    display_title = coalesce(activityName, "Free Sail"),
    title_boat = infer_from_title(display_title),
    boat_name = coalesce(override_boat, gear_boat, existing_boat, title_boat)
  )

# Query single-activity detail endpoint for any remaining unresolved sessions
unresolved_idx <- which(is.na(updated_index$boat_name))
if (length(unresolved_idx) > 0) {
  cat(sprintf("Checking activity details for %d sessions without gear match...\n", length(unresolved_idx)))
  for (idx in unresolved_idx) {
    id <- updated_index$activity_id[idx]
    det_res <- GET(url = paste0(base_url, "/activity-service/activity/", id), auth_header)
    if (status_code(det_res) == 200) {
      det_json <- content(det_res, as = "text", encoding = "UTF-8") %>% fromJSON(flatten = TRUE)
      pk <- det_json$metadataDTO.gearPk %||% det_json$gearPk %||% NA_real_
      if (!is.na(pk)) {
        updated_index$boat_name[idx] <- map_gear_pk(as.numeric(pk))
      }
    }
  }
}

updated_index <- updated_index %>%
  mutate(
    boat_name = replace_na(boat_name, "Unknown Boat"),
    dropdown_label = paste(display_title, "-", boat_name),
    csv_distance = round(as.numeric(distance) / 1852, 2),
    secs = round(as.numeric(duration)),
    trim_start_gmt = ymd_hms(startTimeGMT, tz = "UTC"),
    csv_elapsed_time = sprintf("%02d:%02d:%02d", secs %/% 3600, (secs %% 3600) %/% 60, secs %% 60),
    local_time_str = str_sub(startTimeLocal, 1, 16)
  ) %>%
  filter(file.exists(file.path("data", file_name))) %>%
  select(activity_id, file_name, boat_name, display_title, dropdown_label,
         csv_distance, csv_elapsed_time, local_time_str, secs, trim_start_gmt)

saveRDS(updated_index, "metadata_index.rds")
cat("Updated metadata_index.rds with", nrow(updated_index), "sailing activities.\n")

# Print any remaining Unknown Boat IDs so you can inspect or add to boat_overrides.csv
unknowns <- updated_index %>% filter(boat_name == "Unknown Boat")
if (nrow(unknowns) > 0) {
  cat("\nSessions still marked 'Unknown Boat' (add to boat_overrides.csv if needed):\n")
  print(unknowns %>% select(activity_id, local_time_str, display_title))
}