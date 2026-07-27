# Boreal Caribou Vital Rates Dashboard
# StudyArea2 boundaries

library(shiny)
library(sf)
library(plyr)
library(dplyr)
library(lubridate)
library(survival)
library(DT)

if (!requireNamespace("taigatools", quietly = TRUE))
  install.packages("taigatools", 
                   repos = c("https://chlobeau.r-universe.dev", 
                             "https://cloud.r-project.org"))

library(taigatools)

# TuktuTools was being difficult to download from GitHub - this is the only
# function we need:
addBioYear <- function(df, bioStart){
  df$bioYear = ifelse(leap_year(df$Time) == FALSE & (yday(df$Time) < bioStart), year(df$Time) -1, 
                      ifelse(leap_year(df$Time) & (yday(df$Time) < bioStart+1), year(df$Time) -1, year(df$Time)))
  return(df)
}

# UI ----

ui <- fluidPage(
  
  tags$head(
    tags$style(HTML("
      @import url('https://fonts.googleapis.com/css2?family=Source+Sans+Pro:wght@300;400;600;700&display=swap');
      
      body {
        font-family: 'Source Sans Pro', sans-serif;
        background-color: #fafafa;
        color: #2d2d2d;
      }
      
      .title-bar {
        background: linear-gradient(135deg, #1a3a2a 0%, #2d5a3f 100%);
        color: white;
        padding: 20px 30px;
        margin: -15px -15px 20px -15px;
        border-bottom: 3px solid #4a8f6d;
      }
      .title-bar h2 {
        margin: 0;
        font-weight: 700;
        font-size: 24px;
        letter-spacing: 0.5px;
      }
      .title-bar p {
        margin: 5px 0 0 0;
        font-weight: 300;
        opacity: 0.85;
        font-size: 14px;
      }
      
      .sidebar-panel {
        background: white;
        border: 1px solid #e0e0e0;
        border-radius: 6px;
        padding: 20px;
      }
      
      .section-header {
        font-weight: 600;
        font-size: 13px;
        text-transform: uppercase;
        letter-spacing: 1px;
        color: #1a3a2a;
        border-bottom: 2px solid #4a8f6d;
        padding-bottom: 6px;
        margin-bottom: 12px;
        margin-top: 18px;
      }
      .section-header:first-child { margin-top: 0; }
      
      .btn-primary {
        background-color: #2d5a3f;
        border-color: #1a3a2a;
        font-weight: 600;
      }
      .btn-primary:hover {
        background-color: #1a3a2a;
      }
      
      .nav-tabs > li > a {
        color: #2d5a3f;
        font-weight: 600;
      }
      .nav-tabs > li.active > a {
        color: #1a3a2a;
        border-bottom: 2px solid #4a8f6d;
      }
      
      .status-box {
        background: #f0f7f3;
        border: 1px solid #c8e0d2;
        border-radius: 4px;
        padding: 10px 14px;
        margin: 8px 0;
        font-size: 13px;
      }
      .status-box.error {
        background: #fdf0f0;
        border-color: #e0c8c8;
      }
      
      .help-text {
        font-size: 12px;
        color: #888;
        margin-top: 4px;
      }
    "))
  ),
  
  div(class = "title-bar",
      h2("Boreal Caribou Vital Rates"),
      p("StudyArea2 boundaries | Composition, survival, & population growth")
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      div(class = "sidebar-panel",
          
          # --- Composition data ---
          div(class = "section-header", "Composition Data"),
          radioButtons("comp_source", NULL,
                       choices = c("Use existing data" = "existing",
                                   "Upload new CSV" = "upload_new",
                                   "Append to existing" = "append"),
                       selected = "existing"),
          conditionalPanel(
            condition = "input.comp_source != 'existing'",
            fileInput("comp_file", "Upload composition CSV",
                      accept = ".csv"),
            div(class = "help-text",
                "Required columns: Date, Latitude, Longitude, Cow, Bull, Calf, Yearling, Unk")
          ),
          
          # --- Survival data ---
          div(class = "section-header", "Survival Data"),
          radioButtons("surv_source", NULL,
                       choices = c("Use existing data" = "existing",
                                   "Upload new CSV" = "upload_new",
                                   "Append to existing" = "append"),
                       selected = "existing"),
          conditionalPanel(
            condition = "input.surv_source != 'existing'",
            fileInput("surv_file", "Upload survival CSV",
                      accept = ".csv"),
            div(class = "help-text",
                "Required columns: ID, Sex, startDate, endDate, Status (Mort/Cens)")
          ),
          
          # --- Herd assignments ---
          div(class = "section-header", "Herd Assignments"),
          radioButtons("herd_source", NULL,
                       choices = c("Use existing data" = "existing",
                                   "Upload new CSV" = "upload_new",
                                   "Append to existing" = "append"),
                       selected = "existing"),
          conditionalPanel(
            condition = "input.herd_source != 'existing'",
            fileInput("herd_file", "Upload herd assignments CSV",
                      accept = ".csv"),
            div(class = "help-text",
                "Required columns: ID, bioYear, StudyArea2")
          ),
          
          br(),
          actionButton("run_btn", "Calculate Vital Rates",
                       class = "btn-primary btn-block",
                       icon = icon("calculator")),
          br(),
          uiOutput("status_msg"),
          
          # --- Filters (appear after calculation) ---
          uiOutput("filter_ui")
      )
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        id = "main_tabs",
        
        tabPanel("Recruitment",
                 br(),
                 plotOutput("recruitment_plot", height = "auto"),
                 br(),
                 DTOutput("recruitment_table")
        ),
        
        tabPanel("Survival",
                 br(),
                 plotOutput("survival_plot", height = "auto"),
                 br(),
                 DTOutput("survival_table")
        ),
        
        tabPanel("Lambda",
                 br(),
                 plotOutput("lambda_plot", height = "auto"),
                 br(),
                 DTOutput("lambda_table")
        ),
        
        tabPanel("Demography Table",
                 br(),
                 downloadButton("download_demog", "Download CSV"),
                 br(), br(),
                 DTOutput("demog_table")
        ),
        
        tabPanel("Map",
                 br(),
                 uiOutput("map_year_ui"),
                 br(),
                 plotOutput("boundary_map", height = "600px")
        )
      )
    )
  )
)

# SERVER ----

server <- function(input, output, session) {
  
  # --- Load bundled data ---
  bundled <- reactiveValues()
  
  observe({
    load("data/studyAreaBounds2025.rda")
    load("data/varyingBounds.rda")
    bundled$bounds2 <- bounds2 |>
      subset(!StudyArea2 %in% c("Sahtu", "GSA North", "GSA South", "Calendar", "Maxhamish"))
    
    load("data/cleanComp.rda")
    bundled$cleanComp <- cleanComp
    
    load("data/cleanSurv_20251217.rda")
    bundled$survival <- survival
    
    load("data/herd_assignments_noBC.rda")
    bundled$ids_annual <- ids_annual
    
    load("data/nwt_lakes.rda")
    bundled$nwt_lakes <- nwt_lakes
    
    load("data/provinces.rda")
    bundled$provinces <- provinces
  })
  
  # --- Reactive: composition data ---
  comp_data <- reactive({
    req(bundled$cleanComp)
    
    if (input$comp_source == "existing") {
      return(bundled$cleanComp)
    }
    
    req(input$comp_file)
    new_data <- read.csv(input$comp_file$datapath)
    
    required <- c("Date", "Latitude", "Longitude", "Cow", "Bull", "Calf", "Yearling", "Unk")
    missing <- setdiff(required, names(new_data))
    validate(need(length(missing) == 0,
                  paste("Missing columns:", paste(missing, collapse = ", "))))
    
    new_data$Date <- as.Date(new_data$Date)
    new_data$Year <- year(new_data$Date)
    new_data$bioYear <- ifelse(yday(new_data$Date) >= 92,
                               year(new_data$Date),
                               year(new_data$Date) - 1)
    
    if (input$comp_source == "append") {
      shared_cols <- intersect(names(bundled$cleanComp), names(new_data))
      combined <- bind_rows(
        bundled$cleanComp |> dplyr::select(all_of(shared_cols)),
        new_data |> dplyr::select(all_of(shared_cols))
      )
      return(combined)
    }
    
    return(new_data)
  })
  
  # --- Reactive: survival data ---
  surv_data <- reactive({
    req(bundled$survival)
    
    if (input$surv_source == "existing") {
      return(bundled$survival)
    }
    
    req(input$surv_file)
    new_data <- read.csv(input$surv_file$datapath)
    
    required <- c("ID", "Sex", "startDate", "endDate", "Status")
    missing <- setdiff(required, names(new_data))
    validate(need(length(missing) == 0,
                  paste("Missing columns:", paste(missing, collapse = ", "))))
    
    new_data$startDate <- as.Date(new_data$startDate)
    new_data$endDate <- as.Date(new_data$endDate)
    
    if (input$surv_source == "append") {
      shared_cols <- intersect(names(bundled$survival), names(new_data))
      combined <- bind_rows(
        bundled$survival |> dplyr::select(all_of(shared_cols)),
        new_data |> dplyr::select(all_of(shared_cols))
      )
      return(combined)
    }
    
    return(new_data)
  })
  
  # --- Reactive: herd assignments ---
  herd_data <- reactive({
    req(bundled$ids_annual)
    
    if (input$herd_source == "existing") {
      return(bundled$ids_annual)
    }
    
    req(input$herd_file)
    new_data <- read.csv(input$herd_file$datapath)
    
    required <- c("ID", "bioYear", "StudyArea2")
    missing <- setdiff(required, names(new_data))
    validate(need(length(missing) == 0,
                  paste("Missing columns:", paste(missing, collapse = ", "))))
    
    if (input$herd_source == "append") {
      shared_cols <- intersect(names(bundled$ids_annual), names(new_data))
      combined <- bind_rows(
        bundled$ids_annual |> dplyr::select(all_of(shared_cols)),
        new_data |> dplyr::select(all_of(shared_cols))
      )
      return(combined)
    }
    
    return(new_data)
  })
  
  # --- Main calculation ---
  results <- reactiveValues(
    recruitment = NULL,
    annual_survival = NULL,
    lambda_df = NULL,
    status = NULL
  )
  
  observeEvent(input$run_btn, {
    
    results$status <- "Calculating..."
    
    tryCatch({
      
      # ---- RECRUITMENT ----
      results$status <- "Processing composition data (buffer grouping)..."
      
      comp <- comp_data()
      bounds2 <- bundled$bounds2
      
      comp_sf <- comp |>
        mutate(lon1 = Longitude, lat2 = Latitude) |>
        st_as_sf(coords = c("lon1", "lat2"), crs = 4326) |>
        mutate(yday = yday(Date))
      
      if (!"bioYear" %in% names(comp_sf)) {
        comp_sf$bioYear <- ifelse(yday(comp_sf$Date) >= 92,
                                  year(comp_sf$Date),
                                  year(comp_sf$Date) - 1)
      }
      
      comp_sf_utm <- st_transform(comp_sf, crs = 32610)
      
      comp_w_buff <- ddply(st_drop_geometry(comp_sf_utm) |>
                             mutate(geometry = st_geometry(comp_sf_utm)),
                           "bioYear", function(x) {
                             x_sf <- st_as_sf(x)
                             st_crs(x_sf) <- 32610
                             addBufferID(sf = x_sf)
                           })
      
      comp_w_buff_sf <- st_as_sf(comp_w_buff)
      st_crs(comp_w_buff_sf) <- 32610
      
      comp_by_centroid <- comp_w_buff_sf |>
        st_drop_geometry() |>
        group_by(bioYear, Year, bufferID, x, y) |>
        dplyr::summarize(
          Cow = sum(Cow, na.rm = TRUE),
          Bull = sum(Bull, na.rm = TRUE),
          Calf = sum(Calf, na.rm = TRUE),
          Yearling = sum(Yearling, na.rm = TRUE),
          Unk = sum(Unk, na.rm = TRUE),
          .groups = "drop"
        ) |>
        mutate(x1 = x, y1 = y) |>
        st_as_sf(coords = c("x1", "y1"), crs = 32610) |>
        st_transform(st_crs(bounds2)) |>
        st_join(bounds2 |> dplyr::select(StudyArea2), left = TRUE)
      
      recruitment <- calculateRecruitment(comp_by_centroid, grouping_col = "StudyArea2")
      results$recruitment <- recruitment
      
      # ---- SURVIVAL ----
      results$status <- "Calculating survival..."
      
      surv <- surv_data()
      herd <- herd_data()
      
      surv_fem <- surv |> subset(Sex == "Female" & !is.na(endDate))
      
      monthly_morts <- ddply(surv_fem, "ID", setupMonthlySurvival)
      monthly_morts <- addBioYear(monthly_morts |> mutate(Time = month_end),
                                  bioStart = 91) |>
        dplyr::select(-Time)
      
      monthly_morts_merged <- merge(monthly_morts, herd, by = c("ID", "bioYear"))
      monthly_morts_merged$grouping_col <- monthly_morts_merged$StudyArea2
      
      monthly_km <- ddply(monthly_morts_merged |> subset(!is.na(StudyArea2)),
                          c("Year", "month", "StudyArea2"),
                          getSurvTable)
      monthly_km$grouping_col <- monthly_km$StudyArea2
      
      annual_survival <- getAnnualSurvival(monthly_km, grouping_col = "StudyArea2")
      results$annual_survival <- annual_survival
      
      # ---- LAMBDA ----
      results$status <- "Running lambda MCMC..."
      
      if (!is.null(recruitment) && !is.null(annual_survival)) {
        surv_cc <- merge(annual_survival, recruitment, by = c("Years", "grouping_col"))
        
        if (nrow(surv_cc) > 0) {
          lambda_df <- ddply(surv_cc, c("Years", "grouping_col"), runLambdaMCMC) |>
            mutate(y1 = as.numeric(substr(Years, 1, 4)))
          results$lambda_df <- lambda_df
        }
      }
      
      results$status <- "Done!"
      
    }, error = function(e) {
      results$status <- paste("Error:", e$message)
    })
  })
  
  # --- Status message ---
  output$status_msg <- renderUI({
    msg <- results$status
    if (is.null(msg)) return(NULL)
    cls <- if (grepl("Error", msg)) "status-box error" else "status-box"
    div(class = cls, msg)
  })
  
  # --- Dynamic filter UI (appears after calculation) ---
  output$filter_ui <- renderUI({
    req(results$recruitment, results$annual_survival, results$lambda_df)
    
    all_areas <- sort(unique(c(
      results$recruitment$grouping_col,
      results$annual_survival$grouping_col,
      results$lambda_df$grouping_col
    )))
    
    all_y1 <- c(
      as.numeric(substr(results$recruitment$Years, 1, 4)),
      as.numeric(substr(results$annual_survival$Years, 1, 4)),
      results$lambda_df$y1
    )
    year_range <- range(all_y1, na.rm = TRUE)
    
    tagList(
      div(class = "section-header", "Filters"),
      checkboxGroupInput("selected_areas", "Study Areas",
                         choices = all_areas,
                         selected = all_areas),
      sliderInput("selected_years", "Year Range",
                  min = year_range[1], max = year_range[2],
                  value = year_range,
                  step = 1, sep = ""),
      div(class = "section-header", "Plot Height"),
      sliderInput("plot_height", "Height per panel (px)",
                  min = 100, max = 300, value = 180, step = 20)
    )
  })
  
  # --- Filtered reactives ---
  filtered_recruitment <- reactive({
    req(results$recruitment, input$selected_areas, input$selected_years)
    results$recruitment |>
      mutate(y1 = as.numeric(substr(Years, 1, 4))) |>
      subset(grouping_col %in% input$selected_areas &
               y1 >= input$selected_years[1] &
               y1 <= input$selected_years[2])
  })
  
  filtered_survival <- reactive({
    req(results$annual_survival, input$selected_areas, input$selected_years)
    results$annual_survival |>
      mutate(y1 = as.numeric(substr(Years, 1, 4))) |>
      subset(grouping_col %in% input$selected_areas &
               y1 >= input$selected_years[1] &
               y1 <= input$selected_years[2])
  })
  
  filtered_lambda <- reactive({
    req(results$lambda_df, input$selected_areas, input$selected_years)
    results$lambda_df |>
      subset(grouping_col %in% input$selected_areas &
               y1 >= input$selected_years[1] &
               y1 <= input$selected_years[2])
  })
  
  # --- Shared base R plot function ---
  plot_vital <- function(df, y_vals, y_lo, y_hi, y_ref, y_lab,
                         col_var = NULL, col_vals = NULL,
                         alpha_var = NULL, y_lim = NULL) {
    
    areas <- unique(df$grouping_col)
    n <- length(areas)
    all_years <- sort(unique(df$Years))
    x_at <- seq_along(all_years)
    x_tick_at <- x_at[seq(1, length(x_at), by = 3)]
    x_tick_lab <- all_years[seq(1, length(all_years), by = 3)]
    
    par(mfrow = c(n, 1),
        mar = c(2, 1, 2, 1),
        oma = c(1, 3, 0, 0),    # left outer margin for shared y label
        mgp = c(2.5, 0.7, 0),
        tck = 0.03)
    
    for (area in areas) {
      d <- df[df$grouping_col == area, ]
      xi <- match(d$Years, all_years)
      
      y  <- d[[y_vals]]
      lo <- d[[y_lo]]
      hi <- d[[y_hi]]
      
      ylim <- if (!is.null(y_lim)) y_lim else
        range(c(lo, hi, y_ref), na.rm = TRUE) * c(0.9, 1.1)
      
      plot(xi, y, type = "n",
           xlim = c(0.5, length(all_years) + 0.5),
           ylim = ylim,
           xlab = "", ylab = "",
           xaxt = "n", bty = "l",
           las = 1, cex.axis = 1.1)
      
      axis(1, at = x_tick_at, labels = x_tick_lab, cex.axis = 1.3)
      abline(h = y_ref, col = "gray60", lty = 2)
      
      final_cols <- mapply(function(col, a) adjustcolor(col, alpha.f = a),
                           if (!is.null(col_var) && !is.null(col_vals)) {
                             ifelse(d[[col_var]], col_vals[2], col_vals[1])
                           } else if (!is.null(col_var)) {
                             d[[col_var]]
                           } else rep("black", nrow(d)),
                           if (!is.null(alpha_var)) d[[alpha_var]] else rep(1, nrow(d)))
      
      for (i in seq_len(nrow(d))) {
        segments(xi[i], lo[i], xi[i], hi[i], col = final_cols[i], lty = 2, lwd = 1.2)
      }
      
      points(xi, y, pch = 19, cex = 2, col = final_cols)
      mtext(area, side = 3, adj = 0, font = 2, cex = 1.1, line = 0.2)
    }
    
    # single shared y axis label
    mtext(y_lab, side = 2, outer = TRUE, line = 1, cex = 1.2)
  }
  
  # --- Reactive plot data ---
  recruitment_plot_r <- reactive({
    req(filtered_recruitment())
    filtered_recruitment() |>
      mutate(small_n = Total <= 3,
             CalfCow_pct = CalfCow * 100,
             LCL_pct = Recruitment_LCL * 100,
             UCL_pct = Recruitment_UCL * 100)
  })
  
  survival_plot_r <- reactive({
    req(filtered_survival())
    filtered_survival() |>
      mutate(
        survival_LCL = ifelse(is.na(survival_LCL), 1, survival_LCL),
        survival_UCL = ifelse(is.na(survival_UCL), 1, survival_UCL),
        small_n = n_survival <= 3
      )
  })
  
  lambda_plot_r <- reactive({
    req(filtered_lambda())
    filtered_lambda() |>
      mutate(
        confident = (lambda < 1 & lambda_UCL < 1) | (lambda > 1 & lambda_LCL > 1),
        pt_color = ifelse(lambda < 1, "#8E063B", "#023FA5"),
        pt_alpha = ifelse(confident, 1, 0.35)
      )
  })
  
  # --- PLOTS ---
  
  output$recruitment_plot <- renderPlot({
    rec <- recruitment_plot_r()
    validate(need(nrow(rec) > 0, "No data for selected filters."))
    plot_vital(rec,
               y_vals = "CalfCow_pct", y_lo = "LCL_pct", y_hi = "UCL_pct",
               y_ref = 28, y_lab = "calf:cow",
               col_var = "small_n", col_vals = c("#882255", "grey70"))
  }, height = function() length(unique(filtered_recruitment()$grouping_col)) * input$plot_height)
  
  output$survival_plot <- renderPlot({
    surv <- survival_plot_r()
    validate(need(nrow(surv) > 0, "No data for selected filters."))
    plot_vital(surv,
               y_vals = "km_survival", y_lo = "survival_LCL", y_hi = "survival_UCL",
               y_ref = 0.85, y_lab = "survival",
               col_var = "small_n", col_vals = c("darkslategrey", "grey70"),
               y_lim = c(0, 1.1))
  }, height = function() length(unique(filtered_survival()$grouping_col)) * input$plot_height)
  
  output$lambda_plot <- renderPlot({
    ldf <- lambda_plot_r()
    validate(need(nrow(ldf) > 0, "No data for selected filters."))
    plot_vital(ldf,
               y_vals = "lambda", y_lo = "lambda_LCL", y_hi = "lambda_UCL",
               y_ref = 1, y_lab = expression("lambda (" * lambda * ")"),
               col_var = "pt_color", alpha_var = "pt_alpha")
  }, height = function() length(unique(filtered_lambda()$grouping_col)) * input$plot_height)
  
  # --- TABLES ---
  
  output$recruitment_table <- renderDT({
    req(filtered_recruitment())
    filtered_recruitment() |>
      dplyr::select(grouping_col, Years, Bulls, Cows, Calves, Unknown = Yrlg,
                    Total, GroupsObs, CalfCow, CalfCow_SE) |>
      mutate(across(where(is.numeric), ~round(., 3))) |>
      rename(Area = grouping_col)
  }, options = list(pageLength = 15, scrollX = TRUE))
  
  output$survival_table <- renderDT({
    req(filtered_survival())
    filtered_survival() |>
      dplyr::select(grouping_col, Years, km_survival, km_se,
                    survival_LCL, survival_UCL, n_survival) |>
      mutate(across(where(is.numeric), ~round(., 3))) |>
      rename(Area = grouping_col)
  }, options = list(pageLength = 15, scrollX = TRUE))
  
  output$lambda_table <- renderDT({
    req(filtered_lambda())
    filtered_lambda() |>
      dplyr::select(grouping_col, Years, lambda, lambda.sd,
                    lambda_LCL, lambda_UCL, km_survival, CalfCow, n_survival) |>
      mutate(across(where(is.numeric), ~round(., 3))) |>
      rename(Area = grouping_col)
  }, options = list(pageLength = 15, scrollX = TRUE))
  
  output$demog_table <- renderDT({
    req(filtered_lambda())
    filtered_lambda() |>
      mutate(
        CalfCow_wCI = paste0(round(CalfCow, 2), " [",
                             round(CalfCow - 1.96 * CalfCow_SE, 2), ", ",
                             round(CalfCow + 1.96 * CalfCow_SE, 2), "]"),
        Survival_wCI = paste0(round(km_survival, 2), " [",
                              round(survival_LCL, 2), ", ",
                              round(survival_UCL, 2), "]"),
        Lambda_wCI = paste0(round(lambda, 2), " [",
                            round(lambda_LCL, 2), ", ",
                            round(lambda_UCL, 2), "]")
      ) |>
      dplyr::select(Area = grouping_col, Years,
                    CalfCow = CalfCow_wCI,
                    Survival = Survival_wCI,
                    Lambda = Lambda_wCI,
                    n_survival) |>
      arrange(Area, Years)
  }, options = list(pageLength = 20, scrollX = TRUE))
  
  # --- Download CSV ---
  output$download_demog <- downloadHandler(
    filename = function() paste0("vital_rates_", Sys.Date(), ".csv"),
    content = function(file) {
      req(filtered_lambda())
      write.csv(filtered_lambda(), file, row.names = FALSE)
    }
  )
  
  # --- Boundary map ---
  # dynamic year selector for map
  output$map_year_ui <- renderUI({
    req(bundled$cleanComp)
    years <- sort(unique(bundled$cleanComp$bioYear))
    sliderInput("map_years", "Composition survey years",
                min = min(years), max = max(years),
                value = c(max(years) - 4, max(years)),
                step = 1, sep = "")
  })
  
  output$boundary_map <- renderPlot({
    req(bundled$bounds2, bundled$cleanComp, input$map_years)
    
    bounds2 <- bundled$bounds2
    comp <- bundled$cleanComp |>
      subset(bioYear >= input$map_years[1] & bioYear <= input$map_years[2]) |>
      subset(!is.na(Longitude) & !is.na(Latitude))
    
    # colors per study area
    areas <- sort(unique(bounds2$StudyArea2))
    sa_cols <- setNames(rainbow(length(areas), alpha = 0.5), areas)
    bounds2$cols <- sa_cols[bounds2$StudyArea2]
    
    # match comp points to study area colors
    comp_sf <- comp |>
      mutate(x1 = Longitude, y1 = Latitude) |>
      st_as_sf(coords = c("x1", "y1"), crs = 4326) |>
      st_transform(st_crs(bounds2))
    comp_joined <- st_join(comp_sf, bounds2 |> dplyr::select(StudyArea2), left = TRUE)
    comp_joined$cols <- sa_cols[comp_joined$StudyArea2]
    comp_joined$cols[is.na(comp_joined$cols)] <- "grey50"
    comp_coords <- st_coordinates(comp_joined)
    
    par(bg = "grey98", mar = rep(0.2, 4))
    plot(st_geometry(bounds2), 
         col = NA, 
         border = sa_cols[bounds2$StudyArea2], 
         lwd = 2.5)
    plot(st_geometry(bundled$nwt_lakes), 
         col = "white", 
         border = adjustcolor("grey", alpha.f = 0.5), 
         add = TRUE)
    plot(st_geometry(bundled$provinces), 
         border = "grey", 
         lty = 3, add = TRUE)
    points(comp_coords[, 1], comp_coords[, 2],
           pch = 19, cex = 0.8,
           col = adjustcolor(comp_joined$cols, alpha.f = 0.7))
    
    legend("bottomleft",
           legend = areas,
           pt.bg = sa_cols,
           pch = 22, pt.cex = 1.8,
           cex = 0.85, bty = "n")
    
    mtext(paste0("Composition surveys ", input$map_years[1], "-", input$map_years[2]),
          side = 3, adj = 0.02, line = -1.5, font = 2, cex = 1.1)
  }, height = 600)
}

# RUN ----

shinyApp(ui = ui, server = server)