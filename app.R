#interim back up with aggregate view working

# Libraries
library(tidyverse)
library(lubridate)
library(shiny)
library(bslib)
library(scales)
library(plotly)
library(readr)
library(sf)
library(shinyjs)
library(shinyauthr)
library(sodium)

# creating a user base
user_base <- data.frame(
  user = c("admin", "guest"),
  password = sapply(
    c("admin123", "guest123"),
    sodium::password_store
  ),
  role = c("admin", "guest"),
  stringsAsFactors = FALSE
)

saveRDS(user_base, "user_base.rds")

# loading user base
user_base <- readRDS("user_base.rds")


# Read Data
hmis <- readRDS("data/upto_apr_2026_hmis_for_app.rds")

population <- readRDS("data/population_lookup.rds")

geo_lookup <- readRDS("data/geo_lookup.rds")


# read sf
sf_geom <- readRDS("data/eth-admin3-v1082-clean-id.RDS")

# standardizing id_1082
sf_geom <- sf_geom |>
  mutate(id_1082 = as.character(id_1082))

# create geography layers
# Ensure valid geometry first
sf_woreda <- st_make_valid(sf_geom)


# Woreda level layer
sf_woreda <- sf_woreda |>
  group_by(region, zone, woreda) |>
  summarise(.groups = "drop") |>
  st_cast("MULTIPOLYGON")

# Zone level layer
sf_zone <- sf_woreda |>
  group_by(region, zone) |>
  summarise(.groups = "drop") |>
  st_cast("MULTIPOLYGON")

# Region level layer
sf_region <- sf_zone |>
  group_by(region) |>
  summarise(.groups = "drop") |>
  st_cast("MULTIPOLYGON")

# Month-year ordering
month_yr_levels <- seq(
  from = as.Date("2020-01-01"),
  to   = as.Date("2026-04-01"),
  by   = "month"
) |>
  format("%b-%Y")

# efy ordering
efy_month_order <- hmis |>
  distinct(
    efy,
    efy_month_num,
    efy_time
  ) |>
  arrange(
    efy,
    efy_month_num
  ) |>
  pull(efy_time)

# standardizing greg year and efy
#efy_levels <- sort(unique(hmis$efy))


# Theme
app_theme <- bs_theme(
  version = 5,
  bootswatch = "sandstone",
  primary = "#0072B2",
  secondary = "#E69F00",
  base_font = font_google("Inter"),
  heading_font = font_google("Inter")
)

# UI
ui <- tagList(
  
  useShinyjs(),
  
  div(
    style = "padding:10px;",
    logoutUI("logout")
  ),
  
  loginUI("login"),
  page_sidebar(
  title = "NMEP Dashboard",
  theme = app_theme,
  tags$head(
    tags$style(HTML("
    /* Value box numbers: shrink aggressively, never clip */
    .bslib-value-box .value,
    .bslib-value-box .value-box-value {
      font-size: clamp(0.85rem, 2.5vw, 2.2rem) !important;
      white-space: nowrap;
      overflow: visible;
      line-height: 1.15;
      text-align: center;
    }

    /* Center content nicely */
    .bslib-value-box .value-box-body {
      display: flex;
      flex-direction: column;
      justify-content: center;
    }

/*KPI titles */

.bslib-value-box .title,
.bslib-value-box .value-box-title {
  font-weight: 500;
  text-align: center;

  /* Part added to prevent weird word breaks */
  white-space: normal;
  overflow-wrap: normal;
  word-break: normal;
  line-height: 1.2;

  /* to ensure full use of available width */
  max-width: 100%;
  padding: 0 6px;
}

/* to improve spacing between title and value */
.bslib-value-box .value-box-body {
  gap: 2px;
}

    /* horizontal scroll support */
    .bslib-value-box {
      overflow-x: auto;
      overflow-y: hidden;
    }

    .bslib-value-box .value,
    .bslib-value-box .value-box-value {
      white-space: nowrap;
      display: inline-block;
    }
  "))
  ),
  
  
  #SIDEBAR
  
  sidebar = sidebar(
    
    width = 320,
    
    # Logo
    div(
      style = "
      display:flex;
      justify-content:center;
      padding-top:10px;
      padding-bottom:15px;
    ",
      img(
        src = "logo.png",
        style = "height:250px; width:auto;"
      )
    ),
    
    accordion(
      
      # 1. Geography Filters
      accordion_panel(
        "Geography",
        
        # 1.1 Region
        selectizeInput(
          inputId = "region",
          label = "Region",
          choices = c(
            "All Regions",
            sort(unique(geo_lookup$region))
          ),
          selected = "All Regions",
          multiple = TRUE
        ),
        
        # 1.2 Zone
        selectizeInput(
          inputId = "zone",
          label = "Zone",
          choices = c(
            "All Zones",
            sort(unique(geo_lookup$zone))
          ),
          selected = "All Zones",
          multiple = TRUE
        ),
        
        # 1.3 Woreda
        selectizeInput(
          inputId = "woreda",
          label = "Woreda",
          choices = NULL,
          selected = "All Woredas",
          multiple = TRUE,
          options = list(
            placeholder = "Select woreda"
          )
        )
      ),
      
      # 2. Time Filters
      
      accordion_panel(
        "Time",
        
        # 2.1 Year
        selectizeInput(
          inputId = "year",
          label = "Gregorian Year",
          choices = c(
            "All Years",
            sort(unique(as.character(hmis$greg_year_ui)))
          ),
          selected = "All Years",
          multiple = TRUE
        ),
        
        # 2.2 Ethiopian Fiscal yeal
        selectizeInput(
          inputId = "efy",
          label = "Ethiopian Fiscal Year",
          choices = c(
            "All FYs",
            sort(unique(hmis$efy))
          ),
          selected = "All FYs",
          multiple = TRUE
        ),
        
        #2.3 Month
        selectizeInput(
          inputId = "month",
          label = "Month",
          choices = c(
            "All Months",
            month.abb
          ),
          selected = "All Months",
          multiple = TRUE
        )
      ),
      
      # 3. Facility-type filter (for Reporting completeness & timeliness)
      
      accordion_panel(
        "Reporting",
        
        selectizeInput(
          inputId = "facility_type",
          label = "Facility Type",
          choices = c(
            "All Facilities",
            sort(unique(
              na.omit(hmis$facility_type)
            ))
          ),
          selected = "All Facilities",
          multiple = TRUE
        )
      ),
      
      open = c("Geography", "Time")
    )
  ),
  
  
  #MAIN BODY
  
  navset_tab(
    # TAB 1: Overview
    nav_panel(
      "Overview",
      
      card(
        card_header("About This Dashboard"),
        card_body(
          p("This dashboard presents routine malaria surveillance data reported through the national Health Management Information System (HMIS)."),
          p("It is designed to support the National Malaria Elimination Program (NMEP) in monitoring malaria burden, trends, and geographic distribution.")
        )
      ),
      
      card(
        card_header("Data Sources"),
        card_body(
          tags$ul(
            tags$li("HMIS Disease report (for species segregations & clinically diagnosed malaria cases) and service report (for malaria tests and positive results)-> Last updated: 1 June 2026, 11:00 EAT (UTC+3)"),
            tags$li("Woreda-level population projections (projected from 2022 population from CSA)"),
            tags$li("The data currently used covers a period from January 2020 to April 2026; reporting periods are selectable by both month, year, and Ethiopian fiscal year.")
          )
        )
      ),
      
      card(
        card_header("Key Indicators"),
        card_body(
          tags$ul(
            tags$li(strong("Test Positivity Rate (TPR): "),
                    "Confirmed malaria cases divided by the number tested."),
            tags$li(strong("Parasitic Incidence: "),
                    "Adjusted malaria cases per 1,000 population (annualized when displayed in monthly view)."),
            
            tags$li(strong("Mortality Rate: "),
                    "Malaria-related deaths per 100,000 population at risk (annualized when displayed in monthly view)."),
            
            tags$li(strong("Note:"),
                    "When aggregated view is selected, values represent the mean annualized rate across selected years."),
            
            tags$li(strong("Data Completeness & Timeliness: "),  
                    "The dashboard shows completeness and timeliness metrics for the HMIS service reports only. Non-zero reporting for completeness and timeliness started after mid-2022, so the plots are filtered to start from 2023.")
          )
        )
      ),
      
      card(
        card_header("Methodological Notes"),
        card_body(
          p(strong("Case Adjustment: "),
            "Clinical malaria cases were adjusted using the test positivity rate (TPR) to better approximate true malaria burden."),
          
          p(strong("Deaths: "),
            "Malaria deaths were derived from inpatient department (IPD) records and include confirmed malaria cases only."),
          
          p(strong("Population Denominator: "),
            "Population data are applied at woreda level and aggregated to zone, region or national level as needed. When multiple years are selected, the average population across years is used."),
          
          p(strong("Risk Population: "),
            "For mortality calculations, 69% of the total population is assumed to be at risk, based on the National Malaria Strategic Plan (2024/25–2026/27)."),
          
          p(strong("Time Adjustment: "),
            "For incomplete reporting periods, case and death counts are annualized to ensure comparability across time."),
          
          p(strong("Important: "),
            "Facility type variables are used only for completeness and timeliness data due to inconsistencies with service and disease datasets; therefore, filtering by facility type is limited to those visualizations.")
        )
      ),
      
      card(
        card_header("How to Use"),
        card_body(
          p("Use the filters on the left to select geography & time period."),
          p("All charts and indicators automatically update based on the selected inputs."),
          p("Note: Age and sex disaggregation are currently unavailable due to data quality and consistency issues identified during data acquisition and processing"),
          p("Note: The Ethiopian Fiscal Year (EFY) runs from July to June. For example, EFY 2018 corresponds to July 2025–June 2026. To avoid conflicting selections, when using the EFY filter, keep the Gregorian Year filter set to 'All Years'. Likewise, when filtering by Gregorian Year, keep the EFY filter set to 'All FYs'.")
        )
      )
    ),
    
    #TAB 2: Dashboard
    nav_panel(
      "Dashboard",
      theme = app_theme,
      
      # ROW 1: MAP + KPIs
      layout_columns(
        col_widths = c(4, 2, 2, 2, 2),
        
        card(
          card_header("Selected Geography"),
          plotlyOutput("region_map", height = "150px"),
          style = "min-height: 150px;"
        ),
        
        value_box(title = "Total Tests", value = textOutput("vb_tested"), theme = "blue"),
        value_box(title = "Confirmed Cases", value = textOutput("vb_confirmed"), theme = "blue"),
        value_box(title = "All Cases", value = textOutput("vb_allcases"), theme = "blue"),
        value_box(title = "Malaria Deaths", value = textOutput("vb_death"), theme = "red")
      ),
      
      
      # ROW 2: PLOTS
      layout_column_wrap(
        width = 1/2,
        gap = "1rem",
        
        # 2.1 Tests & Positivity
        card(
          card_header("Tests & Positivity Trend"),
          radioButtons(
            inputId = "tpr_toggle",
            label = NULL,
            choices = c("Aggregated", "Separate"),
            selected = "Aggregated",
            inline = TRUE
          ),
          plotlyOutput("plot_test_positivity", height = "350px"),
          #card_footer("TPR represents the aggregated test positivity rate across selected geographies unless separated view is selected.")
        ),
        
        # 2.2 Species proportion
        card(
          card_header("Species Proportion"),
          radioButtons(
            inputId = "species_display_type",
            label = NULL,
            choices = c("Aggregate" = "aggregate", "By Month" = "by_month"),
            selected = "aggregate",
            inline = TRUE
          ),
          plotlyOutput("plot_species_proportion", height = "300px")
        ),
        
        # 2.3 Incidence Rate
        card(
          card_header("Parasitic Incidence Rate (per 1,000)"),
          
          radioButtons(
            inputId = "api_view",
            label = NULL,
            choices = c("Aggregated", "By Month"),
            inline = TRUE
          ),
          
          plotlyOutput("plot_incidence", height = "350px")
        ),
        
        # 2.4 Death rate plot card
        card(
          card_header(
            "Malaria-related Death Rate"),
            # Radio buttons inside the header
            radioButtons(
              inputId = "death_view",
              label = NULL,
              choices = c("Aggregated", "By Month"),
              inline = TRUE
            ),
          
          plotlyOutput("plot_death_rate", height = "350px")
        ),
        
        # ROW 3: Reporting performance
        card(
          card_header("Reporting Completeness"),
          
          radioButtons(
            inputId = "completeness_view",
            label = NULL,
            choices = c("Aggregate", "By Month"),
            selected = "Aggregate",
            inline = TRUE
          ),
          
          plotlyOutput("plot_completeness", height = "300px"),
        ),
        
        card(
          card_header("Reporting Timeliness"),
          radioButtons(
            inputId = "timeliness_view",
            label = NULL,
            choices = c("Aggregate", "By Month"),
            selected = "Aggregate",
            inline = TRUE
          ),
          
          plotlyOutput("plot_timeliness", height = "300px")
        )
      )
      
    )
  )
)
)


# Server

server <- function(input, output, session) {
  
  # adding authentication
  logout_init <- callModule(
    shinyauthr::logout,
    id = "logout",
    active = reactive(credentials()$user_auth)
  )
  
  credentials <- callModule(
    shinyauthr::login,
    id = "login",
    data = user_base,
    user_col = user,
    pwd_col = password,
    sodium_hashed = TRUE,
    log_out = reactive(logout_init())
  )
  
  user_role <- reactive({
    
    req(credentials()$user_auth)
    
    credentials()$info$role
  })
  
  # I brought the woreda selection in the server to improve performance
  updateSelectizeInput(
    session,
    "woreda",
    choices = c(
      "All Woredas",
      sort(unique(geo_lookup$woreda))
    ),
    selected = "All Woredas",
    server = TRUE
  )
  
  # 1. HELPERS
  
  kpi_value <- function(x, suffix = "") {
    if (length(x) == 0 || is.na(x) || x == 0) {
      return("No data")
    }
    paste0(format(x, big.mark = ","), suffix)
  }
  
  no_data_plot <- function(msg = "No data available") {
    plotly::plot_ly() |>
      plotly::layout(
        annotations = list(
          x = 0.5, y = 0.5,
          text = msg,
          showarrow = FALSE,
          font = list(size = 14)
        ),
        xaxis = list(visible = FALSE),
        yaxis = list(visible = FALSE)
      )
  }
  
  # exclusivity 
  
  clean_all_selector <- function(input, session, inputId, all_label) {
    
    observeEvent(input[[inputId]], ignoreInit = TRUE, {
      
      sel <- input[[inputId]]
      
      if (is.null(sel)) return()
      
      # Case 1: All + specific --> keep only specific
      if (all_label %in% sel && length(sel) > 1) {
        updateSelectizeInput(
          session,
          inputId,
          selected = setdiff(sel, all_label)
        )
      }
      
      # Case 2: nothing selected --> revert to All
      if (length(sel) == 0) {
        updateSelectizeInput(
          session,
          inputId,
          selected = all_label
        )
      }
      
      # Case 3: only specific values --> do nothing
      # Case 4: only All -> do nothing
    })
  }
  
  # Observers (filter logic)
  clean_all_selector(input, session, "region", "All Regions")
  clean_all_selector(input, session, "zone", "All Zones")
  clean_all_selector(input, session, "woreda", "All Woredas")
  clean_all_selector(input, session, "year", "All Years")
  clean_all_selector(input, session, "efy", "All FYs")
  clean_all_selector(input, session, "month", "All Months")
  clean_all_selector(input, session, "facility_type", "All Facilities")
  
  
  # 2. LOAD STATIC DATA
  
  hmis <- readRDS("data/upto_apr_2026_hmis_for_app.rds")
  population <- readRDS("data/population_lookup.rds")
  geo_lookup <- readRDS("data/geo_lookup.rds")
  sf_geom <- readRDS("data/eth-admin3-v1082-clean-id.RDS")
  
  # standardize IDs
  hmis$id_1082 <- as.character(hmis$id_1082)
  population$id_1082 <- as.character(population$id_1082)
  geo_lookup$id_1082 <- as.character(geo_lookup$id_1082)
  sf_geom$id_1082 <- as.character(sf_geom$id_1082)
  
  # clean geo lookup
  geo_lu <- geo_lookup |>
    distinct(region, zone, woreda) |>
    arrange(region, zone, woreda)
  
  
  # 3. GEOGRAPHY HELPERS (CASCADE FILTERS)
  
  zones_rv <- reactive({
    if (is.null(input$region) || "All Regions" %in% input$region) {
      geo_lu$zone |> unique() |> sort()
    } else {
      geo_lu |>
        filter(region %in% input$region) |>
        distinct(zone) |>
        pull(zone) |>
        sort()
    }
  })
  
  woredas_rv <- reactive({
    df <- geo_lu
    
    if (!is.null(input$region) && !"All Regions" %in% input$region) {
      df <- df |> filter(region %in% input$region)
    }
    
    if (!is.null(input$zone) && !"All Zones" %in% input$zone) {
      df <- df |> filter(zone %in% input$zone)
    }
    
    df |>
      distinct(woreda) |>
      pull(woreda) |>
      sort()
  })
  
  
  # 4. INPUT UPDATERS
  observeEvent(input$region, {
    updateSelectizeInput(
      session,
      "zone",
      choices = c("All Zones", zones_rv()),
      selected = "All Zones"
    )
  })
  
  observeEvent(list(input$region, input$zone), {
    updateSelectizeInput(
      session,
      "woreda",
      choices = c("All Woredas", woredas_rv()),
      selected = "All Woredas"
    )
  }, ignoreInit = TRUE)
  
  
  # 5. BASE FILTER 
  base_filtered <- reactive({
    req(credentials()$user_auth)
    
    df <- hmis
    
    if (!is.null(input$region) && !"All Regions" %in% input$region)
      df <- df |> filter(region %in% input$region)
    
    if (!is.null(input$zone) && !"All Zones" %in% input$zone)
      df <- df |> filter(zone %in% input$zone)
    
    if (!is.null(input$woreda) && !"All Woredas" %in% input$woreda)
      df <- df |> filter(woreda %in% input$woreda)
    
    if (!is.null(input$year) && !"All Years" %in% input$year)
      df <- df |> filter(greg_year_ui %in% input$year)
    
    if (!is.null(input$efy) && !"All FYs" %in% input$efy)
      df <- df |> filter(efy %in% input$efy)
    
    if (!is.null(input$month) && !"All Months" %in% input$month)
      df <- df |> filter(greg_month %in% input$month)
    
    df
  })
  
  
  # 6. Facility-type filer enabled dataset
  #(for only report complteness & timeliness)
  
  filtered_data_facility <- reactive({
    req(credentials()$user_auth)
    
    df <- base_filtered()
    
    if (!is.null(input$facility_type) && !"All Facilities" %in% input$facility_type) {
      df <- df |> filter(facility_type %in% input$facility_type)
    }
    
    df
  })
  
  
  # 7. MASTER ANALYTICAL DATA (WITH POPULATION JOIN)
  
  prepared_data <- reactive({
    req(credentials()$user_auth)
    
    df <- filtered_data_facility()
    
    pop_join <- population |>
      select(region, zone, woreda, greg_year, population)
    
    df |>
      left_join(pop_join,
                by = c("region", "zone", "woreda", "greg_year"))
  })
  
  
  # =========================================================
  # ACTIVE GEOGRAPHY LEVEL
  # =========================================================
  
  # =========================================================
  # 9. ACTIVE MAP LEVEL
  # =========================================================
  
  active_map_level <- reactive({
    
    if (
      !is.null(input$woreda) &&
      !"All Woredas" %in% input$woreda
    ) {
      return("woreda")
    }
    
    if (
      !is.null(input$zone) &&
      !"All Zones" %in% input$zone
    ) {
      return("zone")
    }
    
    if (
      !is.null(input$region) &&
      !"All Regions" %in% input$region
    ) {
      return("region")
    }
    
    "national"
  })
  
  # MAP DATA
  # =========================================================
  
  map_data <- reactive({
    
    req(prepared_data())
    
    level <- active_map_level()
    
    df <- prepared_data()
    
    # =====================================================
    # NATIONAL VIEW
    # =====================================================
    
    if (level == "national") {
      
      map_df <- df |>
        group_by(region, id_1082) |>
        summarise(
          value = sum(value, na.rm = TRUE),
          .groups = "drop"
        )
      
    }
    
    # =====================================================
    # REGION VIEW
    # =====================================================
    
    else if (level == "region") {
      
      map_df <- df |>
        group_by(region, id_1082) |>
        summarise(
          value = sum(value, na.rm = TRUE),
          .groups = "drop"
        )
      
    }
    
    # =====================================================
    # ZONE VIEW
    # =====================================================
    
    else if (level == "zone") {
      
      map_df <- df |>
        group_by(zone, id_1082) |>
        summarise(
          value = sum(value, na.rm = TRUE),
          .groups = "drop"
        )
      
    }
    
    # =====================================================
    # WOREDA VIEW
    # =====================================================
    
    else {
      
      map_df <- df |>
        group_by(woreda, id_1082) |>
        summarise(
          value = sum(value, na.rm = TRUE),
          .groups = "drop"
        )
      
    }
    
    sf_geom |>
      left_join(map_df, by = "id_1082")
  })
  
  
  # Map plot
  output$region_map <- renderPlotly({
    
    req(input$region, input$zone, input$woreda)
    
    selected_regions <- setdiff(input$region, "All Regions")
    selected_zones   <- setdiff(input$zone, "All Zones")
    selected_woredas <- setdiff(input$woreda, "All Woredas")
    
    map_level <- case_when(
      length(selected_woredas) > 0 ~ "woreda",
      length(selected_zones) > 0   ~ "zone",
      length(selected_regions) > 0 ~ "region",
      TRUE ~ "national"
    )
    
    # =========================
    # WOREDA
    # =========================
    if (map_level == "woreda") {
      
      map_data <- sf_woreda |>
        mutate(
          sel = ifelse(woreda %in% selected_woredas, "Selected", "Other"),
          hover = paste0(
            "Woreda: ", woreda,
            "<br>Zone: ", zone,
            "<br>Region: ", region
          )
        )
      
      p <- ggplot(map_data) +
        geom_sf(aes(fill = sel, text = hover), color = NA) +
        scale_fill_manual(values = c(
          "Selected" = "#2C7FB8",
          "Other"    = "#E6E6E6"
        ))
      
      # =========================
      # ZONE
      # =========================
    } else if (map_level == "zone") {
      
      map_data <- sf_zone |>
        mutate(
          sel = ifelse(zone %in% selected_zones, "Selected", "Other"),
          hover = paste0(
            "Zone: ", zone,
            "<br>Region: ", region
          )
        )
      
      p <- ggplot(map_data) +
        geom_sf(aes(fill = sel, text = hover), color = NA) +
        scale_fill_manual(values = c(
          "Selected" = "#2C7FB8",
          "Other"    = "#E6E6E6"
        ))
      
      # =========================
      # REGION
      # =========================
    } else if (map_level == "region") {
      
      map_data <- sf_region |>
        mutate(
          sel = ifelse(region %in% selected_regions, "Selected", "Other"),
          hover = paste0("Region: ", region)
        )
      
      p <- ggplot(map_data) +
        geom_sf(aes(fill = sel, text = hover), color = NA) +
        scale_fill_manual(values = c(
          "Selected" = "#2C7FB8",
          "Other"    = "#E6E6E6"
        ))
      

      # NATIONAL

    } else {
      
      map_data <- sf_region |>
        mutate(
          sel = "All",
          hover = paste0("Region: ", region)
        )
      
      p <- ggplot(map_data) +
        geom_sf(aes(fill = sel, text = hover), 
                color = "#D0D0D0", linewidth = 0.2) +
        scale_fill_manual(values = c("All" = "#2C7FB8"))
    }
    
    

    # FINAL CLEAN THEME

    p <- p +
      theme_void() +
      theme(
        axis.title = element_blank(),
        axis.text  = element_blank(),
        axis.ticks = element_blank(),
        panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA),
        plot.margin = margin(0, 0, 0, 0)
      )
    
    ggplotly(p, tooltip = "text") |>
      layout(
        showlegend = FALSE,
        xaxis = list(visible = FALSE),
        yaxis = list(visible = FALSE),
        margin = list(l = 0, r = 0, t = 0, b = 0)
      )
  })
  

  # KPI: TOTAL TESTED

  output$vb_tested <- renderText({
    
    total_tested <- base_filtered() |>
      dplyr::filter(data_type == "tested") |>
      summarise(total = sum(value, na.rm = TRUE)) |>
      pull(total)
    
    kpi_value(total_tested)
  })
  
  
  # KPI: CONFIRMED CASES (POSITIVES)

  output$vb_confirmed <- renderText({
    
    total_confirmed <- base_filtered() |>
      dplyr::filter(data_type == "positives") |>
      summarise(total = sum(value, na.rm = TRUE)) |>
      pull(total)
    
    kpi_value(total_confirmed)
  })
  
  
  # KPI: TOTAL CASES (CLINICAL + POSITIVE)

  output$vb_allcases <- renderText({
    
    total_cases <- base_filtered() |>
      dplyr::filter(data_type %in% c("positives", "clinical")) |>
      summarise(total = sum(value, na.rm = TRUE)) |>
      pull(total)
    
    kpi_value(total_cases)
  })
  
  
  # KPI: MALARIA DEATHS

  output$vb_death <- renderText({
    req(credentials()$user_auth)
    
    if (user_role() == "guest") {
      return("Restricted")
    }
    
    total_deaths <- base_filtered() |>
      dplyr::filter(
        !data_type %in% c(
          "clinical", "tested", "positives",
          "actual_reports", "actual_reports_ontime",
          "expected_reports"
        ),
        department == "IPD",
        outcome == "Mortality"
      ) |>
      summarise(total = sum(value, na.rm = TRUE)) |>
      pull(total)
    
    kpi_value(total_deaths)
  })
  
  
  # Test TPR plot
  
  output$plot_test_positivity <- renderPlotly({
    
    TOP_N_WOREDAS <- 15
    
    # =========================
    # BASE DATA (correct layer)
    # =========================
    df_all <- base_filtered()
    
    # =========================
    # NO DATA CHECK
    # =========================
    total_tested <- df_all |>
      filter(data_type == "tested") |>
      summarise(total = sum(value, na.rm = TRUE)) |>
      pull(total)
    
    if (nrow(df_all) == 0 || is.na(total_tested) || total_tested == 0) {
      return(no_data_plot())
    }
    
    # =========================
    # KEEP ONLY RELEVANT TYPES
    # =========================
    base_df <- df_all |>
      filter(data_type %in% c("tested", "positives"))
    
    # =========================
    # TIME MODE (EFY vs Gregorian)
    # =========================
    use_efy_time <- !is.null(input$efy) && !"All FYs" %in% input$efy
    
    time_var <- if (use_efy_time) "efy_time" else "month_year"
    
    # =========================
    # GEOGRAPHY LEVEL
    # =========================
    group_var <- dplyr::case_when(
      !is.null(input$woreda) && !"All Woredas" %in% input$woreda ~ "woreda",
      !is.null(input$zone)   && !"All Zones" %in% input$zone     ~ "zone",
      !is.null(input$region) && !"All Regions" %in% input$region ~ "region",
      TRUE ~ "national"
    )
    
    # =========================
    # AGGREGATION
    # =========================
    if (group_var %in% c("region", "zone", "woreda")) {
      
      df_bars <- base_df |>
        group_by(across(all_of(c(group_var, time_var, "data_type")))) |>
        summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
        tidyr::pivot_wider(
          names_from = data_type,
          values_from = value,
          values_fill = 0
        ) |>
        rename(
          group = all_of(group_var),
          time  = all_of(time_var)
        )
      
    } else {
      
      df_bars <- base_df |>
        group_by(across(all_of(c(time_var, "data_type")))) |>
        summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
        tidyr::pivot_wider(
          names_from = data_type,
          values_from = value,
          values_fill = 0
        ) |>
        mutate(group = "National") |>
        rename(time = all_of(time_var))
    }
    
    # =========================
    # ORDER TIME
    # =========================
    df_bars <- df_bars |>
      mutate(
        time = factor(
          time,
          levels = if (use_efy_time) efy_month_order else month_yr_levels
        )
      ) |>
      filter(!is.na(time))
    
    # =========================
    # CLEAN NA
    # =========================
    df_bars <- df_bars |>
      mutate(
        tested = replace_na(tested, 0),
        positives = replace_na(positives, 0)
      )
    
    # =========================
    # LIMIT WOREDA (TOP N)
    # =========================
    if (group_var == "woreda") {
      
      top_groups <- df_bars |>
        group_by(group) |>
        summarise(total_tests = sum(tested, na.rm = TRUE), .groups = "drop") |>
        arrange(desc(total_tests)) |>
        slice_head(n = TOP_N_WOREDAS) |>
        pull(group)
      
      df_bars <- df_bars |>
        filter(group %in% top_groups)
    }
    
    # =========================
    # GROUP ORDER
    # =========================
    group_order <- df_bars |>
      group_by(group) |>
      summarise(total_tests = sum(tested, na.rm = TRUE), .groups = "drop") |>
      arrange(desc(total_tests)) |>
      pull(group)
    
    df_bars <- df_bars |>
      mutate(group = factor(group, levels = group_order))
    
    # =========================
    # PLOT
    # =========================
    p <- plot_ly()
    
    # ---- TEST BARS ----
    p <- p |>
      add_bars(
        data = df_bars,
        x = ~time,
        y = ~tested,
        color = ~group,
        customdata = ~group,
        hovertemplate = "%{customdata}<br>Tests: %{y:,}<extra></extra>"
      )
    
    # =========================
    # TPR LAYER
    # =========================
    if (input$tpr_toggle == "Aggregated") {
      
      tpr_df <- df_bars |>
        group_by(time) |>
        summarise(
          tested = sum(tested, na.rm = TRUE),
          positives = sum(positives, na.rm = TRUE),
          TPR = ifelse(tested == 0, 0, positives / tested * 100),
          .groups = "drop"
        )
      
      p <- p |>
        add_trace(
          data = tpr_df,
          x = ~time,
          y = ~TPR,
          type = "scatter",
          mode = "lines+markers",
          name = "TPR",
          line = list(width = 2),
          marker = list(size = 4),
          yaxis = "y2",
          hovertemplate = "TPR: %{y:.1f}%<extra></extra>"
        )
      
    } else {
      
      tpr_df <- df_bars |>
        group_by(time, group) |>
        summarise(
          tested = sum(tested, na.rm = TRUE),
          positives = sum(positives, na.rm = TRUE),
          TPR = ifelse(tested == 0, 0, positives / tested * 100),
          .groups = "drop"
        )
      
      p <- p |>
        add_trace(
          data = tpr_df,
          x = ~time,
          y = ~TPR,
          color = ~group,
          #name = ~paste(group),
          type = "scatter",
          mode = "lines+markers",
          line = list(width = 2),
          marker = list(size = 4),
          customdata = ~group,
          yaxis = "y2",
          hovertemplate = "%{customdata}<br>TPR: %{y:.1f}%<extra></extra>"
        )
    }
    
    # =========================
    # FINAL LAYOUT
    # =========================
    p |>
      layout(
        barmode = "group",
        showlegend = TRUE,
        
        yaxis = list(title = "Number of Tests"),
        
        yaxis2 = list(
          title = "TPR (%)",
          overlaying = "y",
          side = "right",
          showgrid = FALSE,
          visible = TRUE
        ),
        
        xaxis = list(title = "", tickangle = -90),
        
        margin = list(l = 40, r = 40, t = 10, b = 80)
      )
  })
  
  # Spp proportion plot
  output$plot_species_proportion <- renderPlotly({
    
    # =========================================================
    # BASE DATA
    # =========================================================
    
    df_raw <- base_filtered() |>
      filter(data_type %in% c("pf_conf", "pv_conf", "mixed_conf"))
    
    # ---- NO DATA CHECK ----
    total_cases <- sum(df_raw$value, na.rm = TRUE)
    
    if (nrow(df_raw) == 0 || is.na(total_cases) || total_cases == 0) {
      return(no_data_plot())
    }
    
    # =========================================================
    # SPECIES LABELS
    # =========================================================
    
    df_raw <- df_raw |>
      mutate(
        species_name = recode(
          data_type,
          "pf_conf"    = "P. falciparum",
          "pv_conf"    = "P. vivax",
          "mixed_conf" = "Mixed (Pf/Pv)"
        )
      )
    
    # =========================================================
    # AGGREGATED VIEW (PIE)
    # =========================================================
    
    if (input$species_display_type == "aggregate") {
      
      df <- df_raw |>
        group_by(species_name) |>
        summarise(total = sum(value, na.rm = TRUE), .groups = "drop")
      
      plot_ly(
        df,
        labels = ~species_name,
        values = ~total,
        type = "pie",
        textinfo = "none",
        hoverinfo = "label+value+percent",
        marker = list(colors = c("#2C7FB8", "#41B6C4", "#A1DAB4"))
      ) |>
        layout(
          margin = list(l = 0, r = 0, t = 0, b = 0),
          showlegend = TRUE
        )
      
    } else {
      
      # =========================================================
      # MONTHLY VIEW (STACKED BAR)
      # =========================================================
      
      df <- df_raw |>
        group_by(month_year, species_name) |>
        summarise(total = sum(value, na.rm = TRUE), .groups = "drop") |>
        tidyr::complete(
          month_year = sort(unique(df_raw$month_year)),
          species_name = unique(species_name),
          fill = list(total = 0)
        ) |>
        group_by(month_year) |>
        mutate(
          prop = total / sum(total, na.rm = TRUE) * 100,
          hover_text = paste0(
            "Species: ", species_name,
            "<br>Cases: ", total,
            "<br>Share: ", round(prop, 1), "%"
          )
        ) |>
        ungroup()
      
      df <- df |>
        mutate(
          month_year = factor(month_year, levels = sort(unique(df_raw$month_year)))
        )
      
      plot_ly(
        df,
        x = ~month_year,
        y = ~total,
        color = ~species_name,
        type = "bar",
        hovertext = ~hover_text,
        hoverinfo = "text"
      ) |>
        layout(
          xaxis = list(
            title = "",
            categoryorder = "array",
            categoryarray = sort(unique(df$month_year))
            #nticks = 50
          ),
          barmode = "stack",
          xaxis = list(title = ""),
          yaxis = list(title = "Cases"),
          legend = list(title = list(text = "Species")),
          margin = list(l = 40, r = 20, t = 10, b = 80)
        )
    }
  })
  
  
  # =========================================================
  output$plot_incidence <- renderPlotly({
    
    df <- base_filtered()
    
    # -----------------------------
    # NO DATA CHECK
    # -----------------------------
    total_cases <- df |>
      filter(data_type %in% c("positives", "clinical")) |>
      summarise(total = sum(value, na.rm = TRUE)) |>
      pull(total)
    
    if (is.na(total_cases) || total_cases == 0) {
      return(no_data_plot())
    }
    
    # -----------------------------
    # GEO LEVEL
    # -----------------------------
    geo_var <- case_when(
      !is.null(input$woreda) && !"All Woredas" %in% input$woreda ~ "woreda",
      !is.null(input$zone) && !"All Zones" %in% input$zone ~ "zone",
      !is.null(input$region) && !"All Regions" %in% input$region ~ "region",
      TRUE ~ "national"
    )
    
    # -----------------------------
    # CASE PREP (your trusted logic)
    # -----------------------------
    df_cases <- df |>
      filter(data_type %in% c("tested", "positives", "clinical")) |>
      group_by(region, zone, woreda, greg_year, greg_date, month_year, data_type) |>
      summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
      tidyr::pivot_wider(
        names_from = data_type,
        values_from = value,
        values_fill = 0
      ) |>
      mutate(
        tpr = ifelse(tested == 0, 0, positives / tested),
        adjusted_cases = positives + clinical * tpr
      )
    
    # -----------------------------
    # POPULATION (SAFE)
    # -----------------------------
    pop_df <- population |>
      mutate(
        greg_year = year,
        population = as.numeric(population)
      ) |>
      select(region, zone, woreda, greg_year, population)
    
    # -----------------------------
    # FILTER + POP AGGREGATION
    # -----------------------------
    if (geo_var == "woreda") {
      
      df_cases <- df_cases |> filter(woreda %in% input$woreda)
      
      pop_geo <- pop_df |>
        group_by(woreda, greg_year) |>
        summarise(population = sum(population, na.rm = TRUE), .groups = "drop")
      
      join_key <- c("woreda", "greg_year")
      
    } else if (geo_var == "zone") {
      
      df_cases <- df_cases |> filter(zone %in% input$zone)
      
      pop_geo <- pop_df |>
        group_by(zone, greg_year) |>
        summarise(population = sum(population, na.rm = TRUE), .groups = "drop")
      
      join_key <- c("zone", "greg_year")
      
    } else if (geo_var == "region") {
      
      df_cases <- df_cases |> filter(region %in% input$region)
      
      pop_geo <- pop_df |>
        group_by(region, greg_year) |>
        summarise(population = sum(population, na.rm = TRUE), .groups = "drop")
      
      join_key <- c("region", "greg_year")
      
    } else {
      
      df_cases <- df_cases |> mutate(national = "National")
      
      pop_geo <- pop_df |>
        group_by(greg_year) |>
        summarise(population = sum(population, na.rm = TRUE), .groups = "drop") |>
        mutate(national = "National")
      
      join_key <- c("national", "greg_year")
    }
    
    # -----------------------------
    # AGGREGATED VIEW (CORRECT API)
    # -----------------------------
    if (input$api_view == "Aggregated") {
      
      df_api <- df_cases |>
        group_by(.data[[geo_var]], greg_year) |>
        summarise(
          cases = sum(adjusted_cases, na.rm = TRUE),
          months = n_distinct(greg_date),
          .groups = "drop"
        ) |>
        left_join(pop_geo, by = join_key) |>
        mutate(
          cases_annual = ifelse(months < 12, cases * 12 / months, cases),
          api = (cases_annual / population) * 1000
        ) |>
        group_by(.data[[geo_var]]) |>
        summarise(
          api = sum(cases_annual, na.rm = TRUE) /
            sum(population, na.rm = TRUE) * 1000,
          .groups = "drop"
        ) |>
        filter(is.finite(api))
      
      gg <- ggplot(df_api,
                   aes(
                     x = reorder(.data[[geo_var]], api),
                     y = api,
                     text = paste0("API: ", round(api, 1), " per 1,000")
                   )) +
        geom_col(fill = "#2C7FB8") +
        coord_flip() +
        theme_minimal() +
        labs(x = "", y = "Parasitic Incidence per 1,000")
      
      ggplotly(gg, tooltip = "text")
      
    } else {
      
      # -----------------------------
      # MONTHLY VIEW (CORRECT RATE)
      # -----------------------------
      df_monthly <- df_cases |>
        group_by(.data[[geo_var]], greg_date, greg_year) |>
        summarise(
          monthly_cases = sum(adjusted_cases, na.rm = TRUE),
          .groups = "drop"
        ) |>
        left_join(pop_geo, by = join_key) |>
        mutate(
          api = (monthly_cases * 12 / population) * 1000
        ) |>
        filter(is.finite(api))
      
      plot_ly(
        df_monthly,
        x = ~greg_date,
        y = ~api,
        color = as.formula(paste0("~", geo_var)),
        type = "scatter",
        mode = "lines+markers",
        marker = list(size = 4),
        text = ~paste0(round(api, 1), " per 1,000"),
        hoverinfo = "text"
      ) |>
        layout(
          xaxis = list(
            title = "",
            tickformat = "%b %Y",
            tickangle = -90
          ),
          yaxis = list(
            title = "Parasitic Incidence per 1,000"
          ),
          showlegend = TRUE
        )
    }
  })
  
  # Mortality plot
  output$plot_death_rate <- renderPlotly({
    
    df <- base_filtered()
    
    # -----------------------------
    # NO DATA CHECK
    # -----------------------------
    total_deaths <- df |>
      filter(
        data_type %in% c("pf_conf", "pv_conf", "pm_conf", "po_conf", "mixed_conf"),
        department == "IPD",
        outcome == "Mortality"
      ) |>
      summarise(total = sum(value, na.rm = TRUE)) |>
      pull(total)
    
    if (is.na(total_deaths) || total_deaths == 0) {
      return(no_data_plot())
    }
    
    # -----------------------------
    # GEO LEVEL
    # -----------------------------
    geo_var <- case_when(
      !is.null(input$woreda) && !"All Woredas" %in% input$woreda ~ "woreda",
      !is.null(input$zone) && !"All Zones" %in% input$zone ~ "zone",
      !is.null(input$region) && !"All Regions" %in% input$region ~ "region",
      TRUE ~ "national"
    )
    
    # -----------------------------
    # DEATH DATA (HMIS LOGIC)
    # -----------------------------
    df_deaths <- df |>
      filter(
        data_type %in% c("pf_conf", "pv_conf", "pm_conf", "po_conf", "mixed_conf"),
        department == "IPD",
        outcome == "Mortality"
      ) |>
      group_by(region, zone, woreda, greg_year, greg_date, month_year) |>
      summarise(total_death = sum(value, na.rm = TRUE), .groups = "drop")
    
    # -----------------------------
    # POPULATION
    # -----------------------------
    pop_df <- population |>
      mutate(
        greg_year = year,
        population = as.numeric(population)
      ) |>
      select(region, zone, woreda, greg_year, population)
    
    # -----------------------------
    # FILTER + POPULATION JOIN
    # -----------------------------
    if (geo_var == "woreda") {
      
      df_deaths <- df_deaths |> filter(woreda %in% input$woreda)
      
      pop_geo <- pop_df |>
        group_by(woreda, greg_year) |>
        summarise(population = sum(population, na.rm = TRUE), .groups = "drop")
      
      join_key <- c("woreda", "greg_year")
      
    } else if (geo_var == "zone") {
      
      df_deaths <- df_deaths |> filter(zone %in% input$zone)
      
      pop_geo <- pop_df |>
        group_by(zone, greg_year) |>
        summarise(population = sum(population, na.rm = TRUE), .groups = "drop")
      
      join_key <- c("zone", "greg_year")
      
    } else if (geo_var == "region") {
      
      df_deaths <- df_deaths |> filter(region %in% input$region)
      
      pop_geo <- pop_df |>
        group_by(region, greg_year) |>
        summarise(population = sum(population, na.rm = TRUE), .groups = "drop")
      
      join_key <- c("region", "greg_year")
      
    } else {
      
      df_deaths <- df_deaths |> mutate(national = "National")
      
      pop_geo <- pop_df |>
        group_by(greg_year) |>
        summarise(population = sum(population, na.rm = TRUE), .groups = "drop") |>
        mutate(national = "National")
      
      join_key <- c("national", "greg_year")
    }
    
    # -----------------------------
    # AGGREGATED VIEW (YEARLY + MEAN)
    # -----------------------------
    if (input$death_view == "Aggregated") {
      
      df_yearly <- df_deaths |>
        group_by(.data[[geo_var]], greg_year) |>
        summarise(
          deaths = sum(total_death, na.rm = TRUE),
          months = n_distinct(greg_date),
          .groups = "drop"
        ) |>
        left_join(pop_geo, by = join_key) |>
        mutate(
          deaths_annual = ifelse(months < 12, deaths * 12 / months, deaths),
          mortality_rate = (deaths_annual / (population * 0.69)) * 100000
        ) |>
        group_by(.data[[geo_var]]) |>
        summarise(
          mortality_per_100k =
            sum(deaths_annual, na.rm = TRUE) /
            (sum(population, na.rm = TRUE) * 0.69) *
            100000,
          .groups = "drop"
        ) |>
        filter(is.finite(mortality_per_100k))
      
      p <- ggplot(
        df_yearly,
        aes(
          x = reorder(.data[[geo_var]], mortality_per_100k),
          y = mortality_per_100k,
          text = paste0(round(mortality_per_100k, 1), " per 100,000")
        )
      ) +
        geom_col(fill = "#D95F02") +
        coord_flip() +
        theme_minimal() +
        labs(x = "", y = "Mortality per 100,000")
      
      ggplotly(p, tooltip = "text")
      
    } else {
      
      # -----------------------------
      # MONTHLY VIEW
      # -----------------------------
      df_monthly <- df_deaths |>
        group_by(.data[[geo_var]], greg_date, greg_year) |>
        summarise(
          monthly_deaths = sum(total_death, na.rm = TRUE),
          .groups = "drop"
        ) |>
        left_join(pop_geo, by = join_key) |>
        mutate(
          mortality_per_100k = (monthly_deaths * 12 / (population * 0.69)) * 100000
        ) |>
        filter(is.finite(mortality_per_100k))
      
      plot_ly(
        df_monthly,
        x = ~greg_date,
        y = ~mortality_per_100k,
        color = as.formula(paste0("~", geo_var)),
        type = "scatter",
        mode = "lines+markers",
        marker = list(size = 4),
        text = ~paste0(round(mortality_per_100k, 1), " per 100,000"),
        hoverinfo = "text"
      ) |>
        layout(
          xaxis = list(
            title = "",
            tickformat = "%b %y",
            tickangle =-90
          ),
          yaxis = list(
            title = "mortality_per_100k"
          ),
          showlegend = TRUE
        )
    }
  })
  
  # Report completeness plot
  output$plot_completeness <- renderPlotly({
    
    df <- filtered_data_facility()
    
    # -----------------------------
    # FILTER YEAR (KEEP AS YOU HAD)
    # -----------------------------
    df <- df |>
      filter(greg_year >= 2023)
    
    df <- df |>
      filter(data_type %in% c("actual_reports", "expected_reports"))
    
    # -----------------------------
    # NO DATA CHECK
    # -----------------------------
    total_expected <- df |>
      filter(data_type == "expected_reports") |>
      summarise(total = sum(value, na.rm = TRUE)) |>
      pull(total)
    
    if (nrow(df) == 0 || is.na(total_expected) || total_expected == 0) {
      return(no_data_plot())
    }
    
    # -----------------------------
    # GEO LOGIC (UNCHANGED)
    # -----------------------------
    geo_var <- dplyr::case_when(
      !is.null(input$woreda) && !"All Woredas" %in% input$woreda ~ "woreda",
      !is.null(input$zone) && !"All Zones" %in% input$zone ~ "zone",
      !is.null(input$region) && !"All Regions" %in% input$region ~ "region",
      TRUE ~ "national"
    )
    
    # -----------------------------
    # AGGREGATION (UNCHANGED LOGIC)
    # -----------------------------
    if (geo_var != "national") {
      
      df_trend <- df |>
        group_by(greg_date, .data[[geo_var]], data_type) |>
        summarise(value = sum(value, na.rm = TRUE), .groups = "drop")
      
    } else {
      
      df_trend <- df |>
        group_by(greg_date, data_type) |>
        summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
        mutate(national = "National")
    }
    
    df_trend <- df_trend |>
      tidyr::pivot_wider(
        names_from = data_type,
        values_from = value,
        values_fill = 0
      ) |>
      mutate(
        completeness = ifelse(
          expected_reports > 0,
          (actual_reports / expected_reports) * 100,
          NA_real_
        )
      ) |>
      arrange(greg_date)
    
    # =====================================================
    # IXED: AGGREGATE VIEW (RESTORED SPEEDOMETER)
    
    if (input$completeness_view == "Aggregate") {
      
      actual <- sum(df_trend$actual_reports, na.rm = TRUE)
      expected <- sum(df_trend$expected_reports, na.rm = TRUE)
      
      value <- ifelse(expected == 0, 0, (actual / expected) * 100)
      
      return(
        plot_ly(
          type = "indicator",
          mode = "gauge+number",
          value = value,
          number = list(suffix = "%"),
          gauge = list(
            axis = list(range = c(40, 100)),
            bar = list(color = "#2C7FB8", thickness = 0.5),
            steps = list(
              list(range = c(40, 80), color = "#D95F02"),
              list(range = c(80, 89), color = "#41B6C4"),
              list(range = c(90, 100), color = "#A1DAB4")
            ),
            threshold = list(
              value = 90,
              line = list(color = "black", width = 2)
            )
          )
        )
      )
    }
    
    # -----------------------------
    # MONTHLY VIEW (UNCHANGED)
    # -----------------------------
    date_range <- range(df_trend$greg_date, na.rm = TRUE)
    n_months <- as.numeric(difftime(date_range[2], date_range[1], units = "days")) / 30
    
    dtick_val <- if (n_months <= 12) "M1" else if (n_months <= 24) "M3" else if (n_months <= 60) "M6" else "M12"
    tick_format_val <- if (n_months > 36) "%Y" else "%b %Y"
    
    plot_ly(
      df_trend,
      x = ~greg_date,
      y = ~completeness,
      color = as.formula(paste0("~", geo_var)),
      type = "scatter",
      mode = "lines+markers",
      marker = list(size = 4),
      text = ~paste0(format(greg_date, "%b %Y"), ": ", round(completeness, 1), "%"),
      hoverinfo = "text"
    ) |>
      layout(
        yaxis = list(title = "% Completeness", range = c(40, 100)),
        xaxis = list(
          title = "",
          tickformat = tick_format_val,
          dtick = dtick_val,
          tickangle = -45
        ),
        shapes = list(
          list(
            type = "line",
            x0 = min(df_trend$greg_date, na.rm = TRUE),
            x1 = max(df_trend$greg_date, na.rm = TRUE),
            y0 = 90,
            y1 = 90,
            line = list(dash = "dash", color = "black")
          )
        ),
        showlegend = TRUE
      )
  })
  
  # Reporting timeliness plot
  output$plot_timeliness <- renderPlotly({
    
    # =====================================================
    # USE FACILITY FILTERED DATA
    # =====================================================
    df <- filtered_data_facility()
    
    # =====================================================
    # FILTER YEAR >= 2023
    # =====================================================
    df <- df |>
      filter(greg_year >= 2023)
    
    # keep only needed variables
    df <- df |>
      filter(data_type %in% c("actual_reports_ontime", "expected_reports"))
    
    # =====================================================
    # NO DATA CHECK
    # =====================================================
    total_expected <- df |>
      filter(data_type == "expected_reports") |>
      summarise(total = sum(value, na.rm = TRUE)) |>
      pull(total)
    
    if (nrow(df) == 0 || is.na(total_expected) || total_expected == 0) {
      return(no_data_plot())
    }
    
    # =====================================================
    # GEO LEVEL
    # =====================================================
    geo_var <- dplyr::case_when(
      !is.null(input$woreda) && !"All Woredas" %in% input$woreda ~ "woreda",
      !is.null(input$zone) && !"All Zones" %in% input$zone ~ "zone",
      !is.null(input$region) && !"All Regions" %in% input$region ~ "region",
      TRUE ~ "national"
    )
    
    # =====================================================
    # AGGREGATION
    # =====================================================
    if (geo_var != "national") {
      
      df_trend <- df |>
        group_by(greg_date, .data[[geo_var]], data_type) |>
        summarise(value = sum(value, na.rm = TRUE), .groups = "drop")
      
    } else {
      
      df_trend <- df |>
        group_by(greg_date, data_type) |>
        summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
        mutate(national = "National")
    }
    
    # =====================================================
    # WIDE FORMAT
    # =====================================================
    df_trend <- df_trend |>
      tidyr::pivot_wider(
        names_from = data_type,
        values_from = value,
        values_fill = 0
      ) |>
      mutate(
        timeliness = ifelse(
          expected_reports > 0,
          (actual_reports_ontime / expected_reports) * 100,
          NA_real_
        )
      ) |>
      arrange(greg_date)
    
    # =====================================================
    # AGGREGATE VIEW (GAUGE)
    # =====================================================
    if (input$timeliness_view == "Aggregate") {
      
      actual <- sum(df_trend$actual_reports_ontime, na.rm = TRUE)
      expected <- sum(df_trend$expected_reports, na.rm = TRUE)
      
      value <- ifelse(expected == 0, 0, (actual / expected) * 100)
      
      p <- plot_ly(
        type = "indicator",
        mode = "gauge+number",
        value = value,
        number = list(suffix = "%"),
        gauge = list(
          axis = list(range = list(40, 100)),
          bar = list(color = "#2C7FB8", thickness = 0.5),
          steps = list(
            list(range = c(40, 80), color = "#D95F02"),
            list(range = c(80, 89), color = "#41B6C4"),
            list(range = c(90, 100), color = "#A1DAB4")
          ),
          threshold = list(
            value = 90,
            line = list(color = "black", width = 2)
          )
        )
      )
      
      return(p)
    }
    
    # =====================================================
    # MONTHLY VIEW
    # =====================================================
    
    date_range <- range(df_trend$greg_date, na.rm = TRUE)
    n_months <- as.numeric(
      difftime(date_range[2], date_range[1], units = "days")
    ) / 30
    
    dtick_val <- if (n_months <= 12) {
      "M1"
    } else if (n_months <= 24) {
      "M3"
    } else if (n_months <= 60) {
      "M6"
    } else {
      "M12"
    }
    
    tick_format_val <- if (n_months > 36) "%Y" else "%b %Y"
    
    p <- plot_ly(
      df_trend,
      x = ~greg_date,
      y = ~timeliness,
      color = as.formula(paste0("~", geo_var)),
      type = "scatter",
      mode = "lines+markers",
      marker = list(size = 4),
      text = ~paste0(
        format(greg_date, "%b %Y"),
        ": ",
        round(timeliness, 1),
        "%"
      ),
      hoverinfo = "text"
    ) |>
      layout(
        yaxis = list(
          title = "% Timeliness",
          range = c(0, 100)
        ),
        xaxis = list(
          title = "",
          tickformat = tick_format_val,
          dtick = dtick_val,
          tickangle = -45
        ),
        shapes = list(
          list(
            type = "line",
            x0 = min(df_trend$greg_date, na.rm = TRUE),
            x1 = max(df_trend$greg_date, na.rm = TRUE),
            y0 = 90,
            y1 = 90,
            line = list(
              dash = "dash",
              color = "black"
            )
          )
        ),
        showlegend = TRUE
      )
    
    p
  })
  
  
}

# --- Run App ---
shinyApp(ui = ui, server = server)


