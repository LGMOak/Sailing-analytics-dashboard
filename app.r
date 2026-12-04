library(shiny)
library(tidyverse)
library(ggplot2)

source("pipeline_helpers.r")

# Show Sync Garmin & Boat Override controls only when running locally (not on Posit Connect / Shiny Server)
IS_LOCAL_SESSION <- Sys.getenv("SHINY_SERVER_VERSION") == ""

# --- 1. SETUP & HELPER FUNCTIONS ---
if (!file.exists("shiny_metadata.rds")) stop("Missing 'shiny_metadata.rds'.")
initial_metadata <- readRDS("shiny_metadata.rds") %>%
  mutate(
    activity_id = as.character(activity_id),
    boat_name = replace_na(boat_name, "Unknown Boat")
  )

initial_fleet_summary <- if (file.exists("fleet_summary.rds")) {
  readRDS("fleet_summary.rds")
} else {
  rebuild_fleet_summary(initial_metadata)
}

# Vibrant, high-contrast fixed color map per boat class
CLASS_PALETTE <- c(
  "F18"           = "#E41A1C", # Bright Red
  "Nacra 17"      = "#FF7F00", # Vivid Orange
  "SL33"          = "#0072B2", # Deep Electric Blue
  "F16"           = "#009E73", # Emerald Green
  "Nacra 15"      = "#984EA3", # Purple
  "B8 Catamaran"  = "#D55E00", # Vermilion / Rust
  "Foiling Viper" = "#F0E442", # Gold / Yellow
  "Switch"        = "#00BFC4"  # Cyan
)

get_class_color_map <- function(classes) {
  fallback <- scales::hue_pal()(length(classes))
  names(fallback) <- classes
  out <- CLASS_PALETTE[classes]
  missing <- is.na(out)
  out[missing] <- fallback[missing]
  names(out) <- classes
  out
}

get_class_choices <- function(meta_df) {
  c("All Classes", sort(unique(meta_df$boat_name)))
}

mean_angle <- function(angles) {
  rad <- angles * pi / 180
  mean_x <- mean(cos(rad), na.rm = TRUE)
  mean_y <- mean(sin(rad), na.rm = TRUE)
  mean_rad <- atan2(mean_y, mean_x)
  (mean_rad * 180 / pi + 360) %% 360
}

state_colors <- c(
  "Upwind" = "red2", 
  "Downwind" = "navyblue", 
  "Reaching" = "deepskyblue",
  "Tacking" = "gold3", 
  "Gybing" = "purple", 
  "Mark Rounding" = "green3",
  "Pre-Start" = "black"
)

scale_x_elapsed <- function(max_posix) {
  total_secs <- as.numeric(difftime(max_posix, as.POSIXct("1970-01-01 00:00:00", tz = "UTC"), units = "secs"))
  fmt <- if (total_secs >= 3600) "%H:%M:%S" else "%M:%S"
  scale_x_datetime(date_labels = fmt, timezone = "UTC")
}

get_class_limits <- function(boat_class) {
  foiling_classes <- c(BOAT_CONFIG$boat_name[BOAT_CONFIG$is_foiling], "All Classes")
  if (boat_class %in% foiling_classes) {
    list(max_kts = 38, wind_mult = 3.2)
  } else {
    list(max_kts = 25, wind_mult = 2.5)
  }
}

# --- 2. USER INTERFACE ---
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      .shiny-plot-output.recalculating, 
      .shiny-bound-output.recalculating {
        opacity: 1 !important;
        transition: none !important;
      }
      .class-checkbox-list .checkbox {
        margin-top: 6px;
        margin-bottom: 6px;
      }
    ")),
    tags$script(HTML("
      $(document).on('shiny:connected', function() {
        $('.selectize-input input').attr('data-bwignore', 'true').attr('autocomplete', 'off');
      });
    "))
  ),
  
  fluidRow(
    column(if (IS_LOCAL_SESSION) 6 else 8, titlePanel("High-Performance Sailing Analytics")),
    column(4, style = "padding-top: 15px;",
           selectInput("selected_class", "Boat Class Filter:",
                       choices = get_class_choices(initial_metadata),
                       selected = "F18", width = "100%")),
    if (IS_LOCAL_SESSION) {
      column(2, style = "padding-top: 40px;",
             actionButton("sync_garmin_btn", "Sync Garmin", icon = icon("sync"),
                          class = "btn-primary", style = "width: 100%;"))
    }
  ),
  hr(),
  
  tabsetPanel(
    tabPanel("Class Statistical Overview",
             br(),
             fluidRow(
               column(2, wellPanel(h4("Total Time Sailed"), h2(textOutput("total_hours")))),
               column(2, wellPanel(h4("Total Distance Sailed"), h2(textOutput("total_distance")))),
               column(2, wellPanel(h4("Class Peak Speed"), h2(textOutput("fleet_max_speed")))),
               column(2, wellPanel(h4("Peak Upwind VMG"), h2(textOutput("peak_upwind_vmg")))),
               column(2, wellPanel(h4("Peak Downwind VMG"), h2(textOutput("peak_downwind_vmg")))),
               column(2, wellPanel(h4("Sessions Logged"), h2(textOutput("session_count"))))
             ),
             hr(),
             uiOutput("overview_main_panels")
    ),
    
    tabPanel("Race Replay & Session Analytics",
             br(),
             sidebarLayout(
               sidebarPanel(
                 width = 3,
                 selectInput("selected_race", "Select Race Session:", choices = NULL),
                 if (IS_LOCAL_SESSION) {
                   div(
                     style = "background: #f8f9fa; padding: 10px; border-radius: 5px; border: 1px solid #dee2e6; margin-bottom: 10px;",
                     selectInput("assign_boat_class", "Assigned Boat Class:", choices = BOAT_CLASSES, width = "100%"),
                     uiOutput("gear_edit_buttons")
                   )
                 },
                 hr(),
                 h4("Interactive Replay Control"),
                 uiOutput("replay_slider"),
                 hr(),
                 h4("Session Quick Summary"),
                 tableOutput("session_quick_stats")
               ),
               
               mainPanel(
                 width = 9,
                 fluidRow(
                   column(6, h4("Race Replay"), plotOutput("replay_map", height = "450px")),
                   column(6, h4("Live Leg & Manoeuvre Analytics"), tableOutput("maneuver_table"), hr(),
                          h4("Dynamic Wind Shift Calculation"), plotOutput("wind_timeline", height = "220px"))
                 ),
                 hr(),
                 fluidRow(
                   column(12, h4("Speed Timeline"), plotOutput("speed_timeline_plot", height = "220px")),
                   column(12, hr(), h4("Speed Profile"), plotOutput("speed_density_plot", height = "220px")),
                   column(12, hr(), h4("Wind & Gust History"), plotOutput("wind_gust_plot", height = "200px")),
                   column(12, hr(), h4("Heart Rate Telemetry"), plotOutput("hr_timeline", height = "200px"))
                 )
               )
             )
    )
  )
)

# --- 3. SERVER LOGIC ---
server <- function(input, output, session) {
  
  meta_rv <- reactiveVal(initial_metadata)
  fleet_rv <- reactiveVal(initial_fleet_summary)
  cache_ver <- reactiveVal(1L)
  
  # --- SYNC GARMIN BUTTON ---
  observeEvent(input$sync_garmin_btn, {
    withProgress(message = "Syncing Garmin Connect...", value = 0, {
      res <- tryCatch({
        run_garmin_sync_and_process(function(msg, val) {
          setProgress(value = val, detail = msg)
        })
      }, error = function(e) {
        showNotification(paste("Sync failed:", e$message), type = "error", duration = 8)
        NULL
      })
      
      if (!is.null(res)) {
        updated_meta <- res$metadata %>%
          mutate(
            activity_id = as.character(activity_id),
            boat_name = replace_na(boat_name, "Unknown Boat")
          )
        meta_rv(updated_meta)
        if (file.exists("fleet_summary.rds")) fleet_rv(readRDS("fleet_summary.rds"))
        cache_ver(cache_ver() + 1L)
        
        current_sel <- input$selected_class
        new_choices <- get_class_choices(updated_meta)
        updateSelectInput(
          session, "selected_class",
          choices = new_choices,
          selected = if (current_sel %in% new_choices) current_sel else "All Classes"
        )
        
        showNotification(
          sprintf("Sync complete! %d new session(s) processed.", res$new_processed),
          type = "message", duration = 5
        )
      }
    })
  })
  
  filtered_metadata <- reactive({
    req(input$selected_class)
    df <- meta_rv()
    if (input$selected_class == "All Classes") {
      df
    } else {
      df %>% filter(boat_name == input$selected_class)
    }
  })
  
  observe({
    meta <- filtered_metadata()
    choices <- setNames(meta$activity_id, meta$dropdown_label)
    current_race_id <- isolate(input$selected_race)
    sel <- if (!is.null(current_race_id) && current_race_id %in% choices) current_race_id else choices[1]
    updateSelectInput(session, "selected_race", choices = choices, selected = sel)
  })
  
  observeEvent(input$selected_race, {
    req(input$selected_race, IS_LOCAL_SESSION)
    row <- meta_rv() %>% filter(activity_id == input$selected_race)
    if (nrow(row) > 0) {
      updateSelectInput(session, "assign_boat_class", selected = row$boat_name[1])
    }
  })
  
  output$gear_edit_buttons <- renderUI({
    req(input$selected_race, input$assign_boat_class, IS_LOCAL_SESSION)
    row <- meta_rv() %>% filter(activity_id == input$selected_race)
    req(nrow(row) > 0)
    
    if (input$assign_boat_class != row$boat_name[1]) {
      fluidRow(
        column(6, actionButton("save_gear_btn", "Save", icon = icon("check"),
                               class = "btn-success btn-sm", style = "width: 100%;")),
        column(6, actionButton("discard_gear_btn", "Discard", icon = icon("times"),
                               class = "btn-default btn-sm", style = "width: 100%;"))
      )
    } else {
      tags$small(style = "color: #6c757d;", "Matches saved boat class.")
    }
  })
  
  observeEvent(input$discard_gear_btn, {
    req(input$selected_race)
    row <- meta_rv() %>% filter(activity_id == input$selected_race)
    if (nrow(row) > 0) {
      updateSelectInput(session, "assign_boat_class", selected = row$boat_name[1])
    }
  })
  
  observeEvent(input$save_gear_btn, {
    req(input$selected_race, input$assign_boat_class)
    act_id <- input$selected_race
    new_boat <- input$assign_boat_class
    
    updated_meta <- save_boat_override(act_id, new_boat)
    if (!is.null(updated_meta)) {
      updated_meta <- updated_meta %>%
        mutate(
          activity_id = as.character(activity_id),
          boat_name = replace_na(boat_name, "Unknown Boat")
        )
      meta_rv(updated_meta)
      if (file.exists("fleet_summary.rds")) fleet_rv(readRDS("fleet_summary.rds"))
      cache_ver(cache_ver() + 1L)
      
      current_sel <- input$selected_class
      new_choices <- get_class_choices(updated_meta)
      updateSelectInput(
        session, "selected_class",
        choices = new_choices,
        selected = if (current_sel %in% new_choices) current_sel else new_boat
      )
      
      showNotification(sprintf("Updated session to %s.", new_boat), type = "message", duration = 4)
    }
  })
  
  # --- DYNAMIC OVERVIEW LAYOUT (ALL CLASSES VS. SINGLE CLASS) ---
  output$overview_main_panels <- renderUI({
    req(input$selected_class, fleet_rv())
    if (input$selected_class == "All Classes") {
      class_counts <- fleet_rv()$kpi %>%
        filter(boat_name != "Unknown Boat") %>%
        count(boat_name, sort = TRUE)
      
      avail_classes <- class_counts$boat_name
      default_checked <- class_counts$boat_name[class_counts$n >= 10]
      if (length(default_checked) == 0) default_checked <- avail_classes
      
      pal <- get_class_color_map(avail_classes)
      choice_names <- lapply(avail_classes, function(cls) {
        n_sess <- class_counts$n[class_counts$boat_name == cls]
        tags$span(
          style = "display: inline-flex; align-items: center; font-weight: 600;",
          tags$span(style = sprintf(
            "display: inline-block; width: 14px; height: 14px; border-radius: 3px; background-color: %s; margin-right: 8px;",
            pal[[cls]]
          )),
          sprintf("%s (%d)", cls, n_sess)
        )
      })
      
      tagList(
        fluidRow(
          column(9,
                 div(style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 8px;",
                     h3("Cross-Class Speed & VMG", style = "margin: 0;"),
                     radioButtons("comp_metric", NULL,
                                  choices = c("VMG" = "vmg",
                                              "Boat Speed" = "speed"),
                                  selected = "vmg", inline = TRUE)
                 ),
                 plotOutput("class_comparison_plot", height = "460px")
          ),
          column(3,
                 div(style = "background: #f8f9fa; padding: 15px; border-radius: 6px; border: 1px solid #dee2e6; margin-top: 36px;",
                     h4("Compare Classes", style = "margin-top: 0;"),
                     tags$p(style = "font-size: 12px; color: #6c757d; margin-bottom: 10px;",
                            "Toggle classes on/off to isolate speed curves:"),
                     div(class = "class-checkbox-list",
                         checkboxGroupInput("compare_classes", NULL,
                                            choiceNames = choice_names,
                                            choiceValues = avail_classes,
                                            selected = default_checked)
                     ),
                     hr(style = "margin: 10px 0;"),
                     fluidRow(
                       column(6, actionButton("comp_select_all", "All", class = "btn-default btn-xs", style = "width: 100%;")),
                       column(6, actionButton("comp_select_major", "10+ Sessions", class = "btn-default btn-xs", style = "width: 100%;"))
                     )
                 )
          )
        ),
        hr(),
        fluidRow(
          column(12,
                 h3("Class Benchmark Summary"),
                 tableOutput("class_comparison_table")
          )
        )
      )
    } else {
      fluidRow(
        column(7, h3("Empirical Polar Diagram"), plotOutput("fleet_polar_plot", height = "500px")),
        column(5, h3("Class Target Matrix"), tableOutput("target_matrix_table"))
      )
    }
  })
  
  observeEvent(input$comp_select_all, {
    req(fleet_rv())
    avail <- fleet_rv()$kpi %>%
      filter(boat_name != "Unknown Boat") %>%
      count(boat_name, sort = TRUE) %>%
      pull(boat_name)
    updateCheckboxGroupInput(session, "compare_classes", selected = avail)
  })
  
  observeEvent(input$comp_select_major, {
    req(fleet_rv())
    major <- fleet_rv()$kpi %>%
      filter(boat_name != "Unknown Boat") %>%
      count(boat_name, sort = TRUE) %>%
      filter(n >= 10) %>%
      pull(boat_name)
    updateCheckboxGroupInput(session, "compare_classes", selected = major)
  })
  
  # --- CLASS AGGREGATES (FROM LIGHTWEIGHT CACHE) ---
  filtered_kpi <- reactive({
    req(input$selected_class, fleet_rv())
    df <- fleet_rv()$kpi
    if (input$selected_class == "All Classes") df else df %>% filter(boat_name == input$selected_class)
  })
  
  output$session_count <- renderText({ nrow(filtered_metadata()) })
  output$total_hours <- renderText({ paste(round(sum(filtered_kpi()$n_rows, na.rm = TRUE) / 3600, 1), "hrs") })
  output$total_distance <- renderText({ paste(round(sum(filtered_kpi()$dist_nm, na.rm = TRUE), 1), "nm") })
  output$fleet_max_speed <- renderText({ paste(round(max(filtered_kpi()$max_speed, na.rm = TRUE), 1), "kts") })
  output$peak_upwind_vmg <- renderText({ paste(round(median(filtered_kpi()$up_vmg_95, na.rm = TRUE), 1), "kts") })
  output$peak_downwind_vmg <- renderText({ paste(round(median(filtered_kpi()$dn_vmg_95, na.rm = TRUE), 1), "kts") })
  
  # --- ALL-CLASSES COMPARISON PLOT ---
  output$class_comparison_plot <- renderPlot({
    req(fleet_rv(), input$comp_metric)
    selected_boats <- input$compare_classes
    if (is.null(selected_boats) || length(selected_boats) == 0) {
      return(ggplot() + theme_void() + geom_text(aes(x = 0, y = 0, label = "Select at least one boat class"), size = 5, color = "grey40"))
    }
    
    foiling_vec <- BOAT_CONFIG$boat_name[BOAT_CONFIG$is_foiling]
    pal <- get_class_color_map(selected_boats)
    
    df <- fleet_rv()$mode %>%
      filter(boat_name %in% selected_boats) %>%
      mutate(
        wind_mult = if_else(boat_name %in% foiling_vec, 3.2, 2.5),
        max_kts = if_else(boat_name %in% foiling_vec, 38, 25),
        # Fine 0.5-knot wind grid for continuous curves
        wind_grid = round(effective_wind * 2) / 2
      ) %>%
      filter(
        speed_knots > 4.5, # Exclude drifting / capsize recovery / luffing
        speed_knots < max_kts,
        speed_knots <= (effective_wind * wind_mult) + 2,
        wind_grid >= 5, wind_grid <= 26
      )
    
    if (nrow(df) < 10) return(ggplot() + theme_void() + geom_text(aes(x = 0, y = 0, label = "Insufficient Data")))
    
    # Require >= 45s in the 0.5-kt bin AND >= 2 separate sessions so one squall/capsize can't skew the tail
    summary_df <- df %>%
      group_by(boat_name, sailing_state, wind_grid) %>%
      filter(n() >= 45, n_distinct(activity_id) >= 2) %>%
      summarise(
        val = if (input$comp_metric == "vmg") {
          quantile(abs_vmg, 0.85, na.rm = TRUE)
        } else {
          quantile(speed_knots, 0.85, na.rm = TRUE)
        },
        .groups = "drop"
      ) %>%
      mutate(sailing_state = factor(sailing_state, levels = c("Upwind", "Downwind")))
    
    if (nrow(summary_df) == 0) {
      return(ggplot() + theme_void() + geom_text(aes(x = 0, y = 0, label = "Insufficient multi-session data for selected class(es)"), size = 4.5, color = "grey40"))
    }
    
    y_label <- if (input$comp_metric == "vmg") "85th Percentile VMG (kts)" else "85th Percentile Boat Speed (kts)"
    
    ggplot(summary_df, aes(x = wind_grid, y = val, color = boat_name, group = boat_name)) +
      geom_point(alpha = 0.25, size = 1.4) +
      geom_smooth(method = "loess", span = 0.5, se = FALSE, linewidth = 1.5) +
      facet_wrap(~ sailing_state, ncol = 1, scales = "free_y") +
      scale_x_continuous(breaks = seq(6, 26, by = 2)) +
      scale_color_manual(values = pal) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "none",
        strip.text = element_text(size = 13, face = "bold"),
        panel.grid.minor = element_blank(),
        axis.title = element_text(face = "bold")
      ) +
      labs(x = "Effective True Wind Speed (kts)", y = y_label)
  }) %>% bindCache(input$comp_metric, input$compare_classes, cache_ver())
  
  # --- ALL-CLASSES COMPARISON TABLE (ALWAYS SHOWS ALL CLASSES) ---
  output$class_comparison_table <- renderTable({
    req(fleet_rv())
    foiling_vec <- BOAT_CONFIG$boat_name[BOAT_CONFIG$is_foiling]
    
    kpi_tbl <- fleet_rv()$kpi %>%
      filter(boat_name != "Unknown Boat") %>%
      group_by(boat_name) %>%
      summarise(
        Sessions = n(),
        Hours = sprintf("%.1f hrs", sum(n_rows, na.rm = TRUE) / 3600),
        Distance = sprintf("%.1f nm", sum(dist_nm, na.rm = TRUE)),
        `Peak Speed` = sprintf("%.1f kts", max(max_speed, na.rm = TRUE)),
        .groups = "drop"
      )
    
    mode_tbl <- fleet_rv()$mode %>%
      filter(boat_name != "Unknown Boat") %>%
      mutate(
        wind_mult = if_else(boat_name %in% foiling_vec, 3.2, 2.5),
        max_kts = if_else(boat_name %in% foiling_vec, 38, 25)
      ) %>%
      filter(speed_knots > 2, speed_knots < max_kts, speed_knots <= (effective_wind * wind_mult) + 2) %>%
      group_by(boat_name, sailing_state) %>%
      summarise(
        vmg_85 = quantile(abs_vmg, 0.85, na.rm = TRUE),
        spd_85 = quantile(speed_knots, 0.85, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(label = sprintf("%.1f kts VMG (%.1f kts Spd)", vmg_85, spd_85)) %>%
      select(boat_name, sailing_state, label) %>%
      pivot_wider(names_from = sailing_state, values_from = label)
    
    kpi_tbl %>%
      left_join(mode_tbl, by = "boat_name") %>%
      arrange(desc(Sessions)) %>%
      rename(
        `Boat Class` = boat_name,
        `Upwind 85th Pct` = Upwind,
        `Downwind 85th Pct` = Downwind
      )
  }, align = "lcccccc", width = "100%") %>% bindCache(cache_ver())
  
  # --- SINGLE-CLASS EMPIRICAL POLAR DIAGRAM ---
  output$fleet_polar_plot <- renderPlot({
    req(input$selected_class, input$selected_class != "All Classes", fleet_rv())
    lims <- get_class_limits(input$selected_class)
    
    df <- fleet_rv()$polar %>%
      filter(
        boat_name == input$selected_class,
        speed_knots < lims$max_kts,
        speed_knots <= (effective_wind * lims$wind_mult) + 2
      )
    
    if (nrow(df) < 5) return(ggplot() + theme_void() + geom_text(aes(x=0, y=0, label="Insufficient Data")))
    
    target_boundary <- df %>%
      group_by(wind_range, twa_bin) %>%
      filter(n() > 5) %>% 
      summarise(target_speed = quantile(speed_knots, 0.95, na.rm = TRUE), .groups = 'drop')
    
    target_mirrored <- target_boundary %>%
      mutate(twa_bin = ifelse(twa_bin == 0, 0, 360 - twa_bin)) %>%
      filter(twa_bin != 0) %>%
      bind_rows(target_boundary) %>%
      arrange(wind_range, twa_bin)
    
    y_max <- ceiling(max(target_mirrored$target_speed, 25) / 5) * 5
    
    ggplot() +
      geom_smooth(data = target_mirrored, aes(x = twa_bin, y = target_speed, color = wind_range), 
                  method = "loess", span = 0.25, se = FALSE, linewidth = 1.2) +
      coord_polar(start = 0) +
      scale_y_continuous(limits = c(0, y_max)) +
      scale_x_continuous(limits = c(0, 360), breaks = seq(0, 330, by = 30)) +
      scale_color_viridis_d(option = "turbo", name = "Effective Wind") +
      theme_minimal() + 
      theme(
        legend.position = "right",
        panel.grid.major = element_line(color = "grey60", linetype = "dashed", linewidth = 0.6),
        panel.grid.minor = element_blank(),
        axis.text.y = element_text(size = 11, face = "bold", color = "black")
      ) +
      labs(x = "True Wind Angle (°)", y = "Boat Speed (kts)")
  }) %>% bindCache(input$selected_class, cache_ver())
  
  # --- SINGLE-CLASS TARGET MATRIX ---
  output$target_matrix_table <- renderTable({
    req(input$selected_class, input$selected_class != "All Classes", fleet_rv())
    lims <- get_class_limits(input$selected_class)
    
    df <- fleet_rv()$mode %>%
      filter(
        boat_name == input$selected_class,
        speed_knots <= (effective_wind * lims$wind_mult) + 2
      )
    
    if (nrow(df) < 5) return(tibble(Message = "No API Wind Data Available"))
    
    df %>%
      group_by(wind_range, Mode = sailing_state) %>%
      filter(n() > 120) %>% 
      summarise(
        Angle = median(dynamic_twa, na.rm = TRUE),
        Speed = quantile(speed_knots, 0.85, na.rm = TRUE),
        VMG = quantile(abs_vmg, 0.85, na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      pivot_longer(cols = c(Angle, Speed, VMG), names_to = "Metric", values_to = "Value") %>%
      mutate(
        Value_str = ifelse(Metric == "Angle", sprintf("%.0f°", Value), sprintf("%.1f kts", Value)),
        Metric = case_when(
          Metric == "Angle" ~ "Target Angle",
          Metric == "Speed" ~ "Target Speed",
          Metric == "VMG"   ~ "Target VMG"
        ),
        Mode = factor(Mode, levels = c("Upwind", "Downwind"))
      ) %>%
      pivot_wider(id_cols = c(wind_range, Metric), names_from = Mode, values_from = Value_str) %>%
      mutate(
        `Wind Range` = as.character(wind_range),
        `Wind Range` = ifelse(duplicated(`Wind Range`), "", `Wind Range`)
      ) %>%
      select(`Wind Range`, Metric, Upwind, Downwind)
    
  }, align = "llcc") %>% bindCache(input$selected_class, cache_ver())
  
  # --- RACE REPLAY ---
  current_race <- reactive({
    req(input$selected_race)
    rds_path <- paste0("processed_data/", input$selected_race, ".rds")
    req(file.exists(rds_path))
    df <- readRDS(rds_path)
    if (nrow(df) > 3600) df <- df %>% filter(row_number() %% 3 == 0)
    
    start_time <- min(df$timestamp)
    df <- df %>% mutate(
      elapsed_sec = as.numeric(difftime(timestamp, start_time, units = "secs")),
      elapsed_posix = as.POSIXct("1970-01-01 00:00:00", tz = "UTC") + elapsed_sec
    )
    return(df)
  })
  
  output$replay_slider <- renderUI({
    df <- current_race()
    sliderInput("replay_posix", NULL, 
                min = min(df$elapsed_posix), 
                max = max(df$elapsed_posix), 
                value = min(df$elapsed_posix), 
                step = 3, animate = animationOptions(interval = 800, loop = FALSE), 
                timeFormat = "%T", timezone = "+0000")
  })
  
  output$replay_map <- renderPlot({
    req(input$replay_posix)
    df <- current_race()
    map_wind_dir <- mean_angle(df$api_wind_dir)
    if (is.nan(map_wind_dir) || is.na(map_wind_dir)) {
      map_wind_dir <- mean_angle(df$leg_wind_dir) 
    }
    
    wind_angle <- map_wind_dir * pi / 180
    mean_lat_rad <- mean(df$position_lat, na.rm = TRUE) * pi / 180
    
    df <- df %>% mutate(
      x_raw = (position_long - mean(position_long, na.rm = TRUE)) * cos(mean_lat_rad),
      y_raw = position_lat - mean(position_lat, na.rm = TRUE),
      x_rot = x_raw * cos(wind_angle) - y_raw * sin(wind_angle),
      y_rot = x_raw * sin(wind_angle) + y_raw * cos(wind_angle)
    )
    
    live_df <- df %>% filter(elapsed_posix <= input$replay_posix) 
    current_pos <- tail(live_df, 1)
    
    live_tws <- ifelse(is.na(current_pos$tws_knots), "--", round(current_pos$tws_knots, 1))
    live_gust <- ifelse(is.na(current_pos$tws_gust_knots), "--", round(current_pos$tws_gust_knots, 1))
    live_dir <- ifelse(is.na(current_pos$api_wind_dir), "--", round(current_pos$api_wind_dir, 0))
    live_spd <- round(current_pos$speed_knots, 1)
    live_vmg <- round(abs(current_pos$dynamic_vmg), 1)
    live_heading <- round(current_pos$cog, 0)
    
    ggplot() +
      geom_path(data = df, aes(x = x_rot, y = y_rot), color = "grey85", linewidth = 0.5) +
      geom_path(data = live_df, aes(x = x_rot, y = y_rot, color = sailing_state, group = 1), linewidth = 1.2) +
      geom_point(data = current_pos, aes(x = x_rot, y = y_rot), size = 4, color = "black") +
      scale_color_manual(values = state_colors) +
      theme_void() + 
      coord_fixed() + 
      labs(
        title = sprintf("Wind: %s kts (Gusts: %s kts) | Direction: %s°", live_tws, live_gust, live_dir),
        subtitle = sprintf("Boat Speed: %s kts   |   VMG: %s kts   |   Heading: %s°", live_spd, live_vmg, live_heading)
      ) +
      theme(
        legend.position = "bottom", 
        legend.title = element_blank(),
        plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
        plot.subtitle = element_text(size = 13, color = "darkblue", face = "bold", hjust = 0.5, margin = margin(t = 5, b = 10))
      )
  })
  
  output$session_quick_stats <- renderTable({
    meta <- meta_rv() %>% filter(activity_id == input$selected_race)
    req(nrow(meta) > 0)
    
    dist_val <- ifelse(is.na(meta$csv_distance), "N/A", paste(round(as.numeric(meta$csv_distance), 2), "nm"))
    time_val <- ifelse(is.na(meta$csv_elapsed_time), "N/A", as.character(meta$csv_elapsed_time))
    
    tibble(
      Metric = c("Date", "Boat", "Distance", "Elapsed Time", "Max Speed"), 
      Value = c(
        as.character(meta$local_time_str), 
        meta$boat_name, 
        dist_val, 
        time_val,
        paste(round(meta$max_speed_kts, 1), "kts")
      )
    )
  }, colnames = FALSE)
  
  output$speed_timeline_plot <- renderPlot({
    req(input$replay_posix)
    full_df <- current_race()
    live_df <- full_df %>% filter(elapsed_posix <= input$replay_posix)
    req(nrow(live_df) > 0)
    
    ggplot() +
      geom_line(data = full_df, aes(x = elapsed_posix, y = speed_knots), color = "grey88", linewidth = 0.6) +
      geom_line(data = live_df, aes(x = elapsed_posix, y = speed_knots, color = sailing_state, group = 1), linewidth = 1) +
      geom_point(data = tail(live_df, 1), aes(x = elapsed_posix, y = speed_knots), color = "black", size = 3) +
      scale_color_manual(values = state_colors) +
      scale_x_elapsed(max(full_df$elapsed_posix)) +
      scale_y_continuous(limits = c(0, NA)) +
      theme_minimal() +
      labs(x = "Elapsed Time", y = "Boat Speed (kts)") +
      theme(legend.position = "top", legend.title = element_blank())
  })
  
  output$speed_density_plot <- renderPlot({
    req(input$replay_posix)
    df <- current_race() %>% filter(elapsed_posix <= input$replay_posix)
    req(nrow(df) > 2)
    
    ggplot(df, aes(x = speed_knots, fill = base_leg, color = base_leg)) +
      geom_density(alpha = 0.4) +
      scale_fill_manual(values = state_colors) +
      scale_color_manual(values = state_colors) +
      theme_minimal() + labs(x = "Boat Speed (Knots)", y = "Density") +
      theme(legend.position = "top", legend.title = element_blank())
  })
  
  output$wind_gust_plot <- renderPlot({
    req(input$replay_posix)
    full_df <- current_race()
    df <- full_df %>% filter(elapsed_posix <= input$replay_posix)
    if (all(is.na(df$tws_knots))) {
      return(ggplot() + theme_void() + geom_text(aes(x=0, y=0, label="No Wind Data Available"), color="grey50"))
    }
    
    ggplot(df, aes(x = elapsed_posix)) +
      geom_ribbon(aes(ymin = tws_knots, ymax = tws_gust_knots), fill = "deepskyblue", alpha = 0.1) +
      geom_line(aes(y = tws_gust_knots), color = "deepskyblue", linewidth = 0.8, linetype = "dashed") +
      geom_line(aes(y = tws_knots), color = "navyblue", linewidth = 1.2) +
      scale_x_elapsed(max(full_df$elapsed_posix)) +
      scale_y_continuous(limits = c(0, NA)) +
      theme_minimal() +
      labs(x = "Elapsed Time", y = "Knots", title = "Solid = Sustained Wind | Dashed = Gusts") +
      theme(plot.title = element_text(size = 10, color = "grey40", face = "italic"))
  })
  
  output$hr_timeline <- renderPlot({
    req(input$replay_posix)
    full_df <- current_race()
    df <- full_df %>% filter(elapsed_posix <= input$replay_posix)
    if (all(is.na(df$heart_rate))) {
      return(ggplot() + theme_void() + geom_text(aes(x=0, y=0, label="No Heart Rate Data Logged for this Session"), color="grey50"))
    }
    
    ggplot(df, aes(x = elapsed_posix, y = heart_rate)) +
      geom_line(color = "firebrick", linewidth = 1) +
      geom_area(fill = "firebrick", alpha = 0.2) +
      scale_x_elapsed(max(full_df$elapsed_posix)) +
      theme_minimal() +
      labs(x = "Elapsed Time", y = "BPM")
  })
  
  output$maneuver_table <- renderTable({
    req(input$replay_posix)
    live_df <- current_race() %>% filter(elapsed_posix <= input$replay_posix)
    req(nrow(live_df) > 0)
    
    live_df %>% 
      group_by(sailing_state) %>%
      summarise(
        raw_sec = n(),
        `Avg Spd (kts)` = round(mean(speed_knots, na.rm = TRUE), 1),
        `Max Spd (kts)` = round(max(speed_knots, na.rm = TRUE), 1),
        `Min Spd (kts)` = round(min(speed_knots, na.rm = TRUE), 1),
        `Avg VMG (kts)` = round(mean(abs(dynamic_vmg), na.rm = TRUE), 1),
        .groups = 'drop'
      ) %>%
      mutate(
        `Time (MM:SS)` = sprintf("%02d:%02d", raw_sec %/% 60, floor(raw_sec %% 60)),
        `Time (%)` = paste0(round((raw_sec / sum(raw_sec)) * 100, 1), "%")
      ) %>%
      arrange(desc(raw_sec)) %>%
      select(`State` = sailing_state, `Time (MM:SS)`, `Avg Spd (kts)`, `Max Spd (kts)`, `Min Spd (kts)`, `Avg VMG (kts)`, `Time (%)`)
  })
  
  output$wind_timeline <- renderPlot({
    req(input$replay_posix)
    df <- current_race() %>% filter(elapsed_posix <= input$replay_posix)
    req(nrow(df) > 0)
    
    df <- df %>% mutate(time_radius = as.numeric(timestamp - min(timestamp)))
    current_wind <- round(tail(df$leg_wind_dir, 1), 0)
    
    ggplot(df, aes(x = leg_wind_dir, y = time_radius, color = factor(leg_id))) +
      geom_path(linewidth = 0.5, alpha = 0.5, aes(group = 1)) +
      geom_point(size = 2) +
      coord_polar(start = 0) +
      scale_x_continuous(limits = c(0, 360), breaks = seq(0, 315, by = 45)) +
      theme_minimal() + 
      labs(x = NULL, y = NULL, title = sprintf("Current Calculated Wind Direction: %s°", current_wind)) +
      theme(legend.position = "none", axis.text.y = element_blank(), plot.title = element_text(size = 13, face = "bold", hjust = 0.5))
  })
}

shinyApp(ui, server)