library(tidyverse)
library(jsonlite)
library(FITfileR)
library(lubridate) 
library(fuzzyjoin) 

print("Mapping local FIT files to Garmin Gear Data...")

# 1. List all FIT files in your local data directory
data_folder <- "data/"
fit_files <- list.files(path = data_folder, pattern = "\\.fit$", full.names = FALSE)

# 2. Extract the clean 11-digit Activity ID from the filenames
file_index <- tibble(
  file_name = fit_files,
  activity_id = str_extract(fit_files, "\\d+")
)

# Function to extract the actual timestamp from the FIT file so we can match it to the CSV
get_fit_start_time <- function(filename) {
  tryCatch({
    raw_data <- readFitFile(paste0(data_folder, filename))
    session_data <- records(raw_data) %>% bind_rows()
    if("timestamp" %in% names(session_data)) {
      return(min(session_data$timestamp, na.rm = TRUE))
    }
    return(as.POSIXct(NA))
  }, error = function(e) return(as.POSIXct(NA)))
}

# Run the time extraction (this might take a moment)
print("Extracting timestamps from FIT files for CSV matching...")
file_index$fit_start_time <- do.call(c, lapply(file_index$file_name, get_fit_start_time))

# 3. Parse your gear_data.json
raw_json <- fromJSON("gear_data.json")

# Create a lookup table of Gear IDs to Boat Names
boat_lookup <- raw_json$gearDTOS[[1]] %>%
  select(gearPk, boat_name = displayName, make_model = customMakeModel) %>%
  mutate(
    final_boat_label = case_when(
      gearPk == 47803258 ~ "SL33",
      gearPk == 47804161 ~ "Custom Foiling",
      gearPk == 47803256 ~ "F18",
      gearPk == 47803253 ~ "Nacra 17 Mk1",
      gearPk == 47803874 ~ "F16",
      gearPk == 47803877 ~ "Foiling Viper",
      gearPk == 47809370 ~ "Nacra 15",
      TRUE ~ boat_name # Fallback just in case
    )
  )

# Unnest all activity mappings across every boat profile
activity_mapping <- bind_rows(raw_json$gearActivityDTOs[[1]]) %>%
  mutate(activity_id = as.character(activityId), gearPk = as.numeric(gearPk))

# Join boat names onto activity IDs
gear_by_activity <- activity_mapping %>%
  left_join(boat_lookup, by = "gearPk") %>%
  select(activity_id, boat_name = final_boat_label) %>%
  distinct()

# 4. Parse Activities.csv
print("Parsing Activities.csv...")
csv_activities <- read_csv("Activities.csv", show_col_types = FALSE) %>%
  janitor::clean_names() %>%
  filter(activity_type %in% c("Sailing", "Boating")) %>%
  mutate(
    # Create a matchable timestamp
    csv_start_time = ymd_hms(date, tz = "UTC") 
  ) %>%
  select(
    csv_start_time, 
    activity_title = title, 
    csv_distance = distance, 
    csv_elapsed_time = elapsed_time
  )

# 5. The Grand Merge
print("Merging Metadata (Timezone Agnostic)...")

# A. Cross-join to find the matching CSV file by ignoring the hour difference
fit_csv_match <- file_index %>%
  cross_join(csv_activities) %>%
  mutate(
    # Calculate difference in total minutes
    diff_mins = abs(as.numeric(difftime(fit_start_time, csv_start_time, units = "mins"))),
    # Find the remainder when divided by 30 mins (handles all global timezones perfectly)
    tz_remainder = diff_mins %% 30,
    tz_error = pmin(tz_remainder, 30 - tz_remainder)
  ) %>%
  # Keep only matches where the minutes align within a 5-minute tolerance
  filter(tz_error < 5) %>%
  group_by(file_name) %>%
  # Tie-breaker: if multiple races started at exactly the same minute on different days, pick the closest day
  arrange(tz_error, diff_mins) %>%
  slice(1) %>%
  ungroup() %>%
  select(file_name, activity_title, csv_distance, csv_elapsed_time, csv_start_time)

# B. Build the Final Index
final_index <- file_index %>%
  left_join(gear_by_activity, by = "activity_id") %>%
  mutate(boat_name = replace_na(boat_name, "Unknown Boat")) %>%
  left_join(fit_csv_match, by = "file_name") %>%
  mutate(
    display_title = coalesce(activity_title, "Free Sail"),
    
    # REMOVED DATE: Clean Dropdown - Just the Title and Boat
    dropdown_label = paste(display_title, "-", boat_name),
    
    # NEW: Save the clean local date and time for the UI summary table
    local_time_str = coalesce(format(csv_start_time, "%Y-%m-%d %H:%M"), format(fit_start_time, "%Y-%m-%d %H:%M UTC"))
  )

saveRDS(final_index, "metadata_index.rds")
print("Successfully built timezone-agnostic index!")