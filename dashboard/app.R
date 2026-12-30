# DRM Risk Intelligence Platform — Shiny dashboard
# Map of the risk class, risk matrix and country profile for one scenario at a time.
# Run from the repo root: shiny::runApp("dashboard")

# =============================================================================
# SECTION 1 — Library imports and constants
# =============================================================================

library(shiny)
library(bslib)
library(leaflet)
library(plotly)
library(dplyr)
library(readr)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

NAVY <- "#003366"
CYAN <- "#00A1D6"

# The only scenarios and horizon for which the sources publish values
SCENARIOS <- c("Baseline" = "baseline", "RCP4.5, 2050" = "rcp45_2050", "RCP8.5, 2050" = "rcp85_2050")

# Same colours as in R/03_visualise.R. Repeated here because the dashboard folder must run alone.
RISK_CLASS_COLOURS <- c("Very Low" = "#DCE9ED", "Low" = "#AED9E0", "Medium" = "#2E86AB",
                        "High" = "#E8A838", "Very High" = "#C0392B")
REGION_COLOURS <- c("South America" = "#1B4F72", "Central America" = "#2E86AB", "Caribbean" = "#E8A838")
REGION_SYMBOLS <- c("South America" = "circle", "Central America" = "triangle-up", "Caribbean" = "square")

# All five axes point the same way: further out is worse
RADAR_DIMS   <- c("hazard_selected", "vulnerability", "lack_coping_capacity", "ews_shortfall", "recovery_shortfall")
RADAR_LABELS <- c("Hazard and exposure", "Vulnerability", "Lack of coping capacity",
                  "Early-warning shortfall", "Recovery shortfall")

# Too small to see or click as polygons
SMALL_ISLANDS <- c("ATG", "BRB", "GRD", "LCA", "VCT", "TTO")

# =============================================================================
# SECTION 2 — Data load at startup (once)
# =============================================================================

# shiny::runApp("dashboard") and source(..., chdir = TRUE) both set the working directory
# to dashboard/, so this relative path resolves in the app and in the tests.
.csv_path <- "data/scores_intermediate.csv"

scores_full <- readr::read_csv(.csv_path, show_col_types = FALSE, na = "")
world_sf    <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
study_isos  <- unique(scores_full$iso3)

# =============================================================================
# SECTION 3 — Helper functions
# =============================================================================

fmt1 <- function(x) ifelse(is.na(x), "no value", formatC(x, format = "f", digits = 1))

#' Scores with the values of one scenario in the columns risk_selected, class_selected
#' and hazard_selected
scenario_data <- function(df, scenario) {
  if (!scenario %in% SCENARIOS) stop("unknown scenario: ", scenario)
  hazard <- if (scenario == "baseline") "hazard_exposure_score" else paste0("hazard_exposure_", scenario)
  dplyr::mutate(
    df,
    risk_selected      = .data[[paste0("risk_", scenario)]],
    class_selected     = factor(.data[[paste0("risk_class_", scenario)]], levels = names(RISK_CLASS_COLOURS)),
    hazard_selected    = .data[[hazard]],
    social             = sqrt(vulnerability * lack_coping_capacity),
    ews_shortfall      = 10 - ews_enablers_score,
    recovery_shortfall = 10 - recovery_readiness_score
  )
}

popup_text <- function(df) {
  paste0(
    "<strong>", df$country, "</strong><br/>",
    "Risk: ", fmt1(df$risk_selected),
    ifelse(is.na(df$class_selected), " (no projection published)", paste0(" (", df$class_selected, ")")), "<br/>",
    "Early-warning enablers: ", ifelse(is.na(df$ews_enablers_score), "no E-1 score", fmt1(df$ews_enablers_score)), "<br/>",
    "Recovery readiness: ", fmt1(df$recovery_readiness_score), "<br/>",
    "Instruments to examine: ", df$finance_options
  )
}

build_scatter_plot <- function(df, selected_iso = "") {
  df <- dplyr::filter(df, !is.na(hazard_selected))
  df$sub_region <- factor(df$sub_region, levels = names(REGION_COLOURS))
  limits <- data.frame(x = seq(1.5, 8, by = 0.05))

  # INFORM rounds to one decimal before it assigns a class: High begins at 5.05, Medium at 3.15
  p <- plot_ly(colors = REGION_COLOURS, symbols = REGION_SYMBOLS) %>%
    add_lines(data = limits, x = ~x, y = ~sqrt(5.05^3 / x), name = "High above this line",
              line = list(color = "#8A949B", width = 1, dash = "dash"), hoverinfo = "skip") %>%
    add_lines(data = limits, x = ~x, y = ~sqrt(3.15^3 / x), name = "Medium above this line",
              line = list(color = "#8A949B", width = 1, dash = "dot"), hoverinfo = "skip") %>%
    add_markers(
      data = df, x = ~hazard_selected, y = ~social,
      color = ~sub_region, symbol = ~sub_region,
      marker = list(size = 11, line = list(width = 1, color = "white")),
      text = ~paste0(country, "<br>Hazard and exposure: ", fmt1(hazard_selected),
                     "<br>Vulnerability: ", fmt1(vulnerability),
                     "<br>Lack of coping capacity: ", fmt1(lack_coping_capacity),
                     "<br>Risk: ", fmt1(risk_selected), " (", class_selected, ")"),
      hoverinfo = "text"
    )

  sel <- df[df$iso3 == selected_iso, ]
  if (nrow(sel) == 1) {
    p <- p %>% add_markers(
      data = sel, x = ~hazard_selected, y = ~social, name = sel$country, hoverinfo = "skip",
      marker = list(size = 18, color = "rgba(0,0,0,0)", line = list(width = 3, color = NAVY))
    )
  }

  p %>%
    layout(
      title  = list(text = "Risk matrix", font = list(color = NAVY)),
      xaxis  = list(title = "Hazard and exposure (0 to 10)", range = c(1.5, 8)),
      yaxis  = list(title = "Vulnerability and lack of coping capacity (0 to 10)", range = c(1.5, 8)),
      legend = list(orientation = "h", y = -0.2, yanchor = "top"),
      margin = list(t = 30, b = 110, l = 60, r = 20)
    ) %>%
    # Materialise the traces: plotly fills $x$data only after plotly_build
    plotly_build()
}

#' One closed polygon per country. An axis without a value is left out, not drawn as zero.
radar_trace <- function(p, values, name, fill, line) {
  ok  <- !is.na(values)
  r   <- unname(values[ok])
  gap <- c(if (is.na(values[["hazard_selected"]])) "no projection", if (is.na(values[["ews_shortfall"]])) "no E-1 score")
  add_trace(
    p, type = "scatterpolar", mode = "lines+markers",
    r = c(r, r[1]), theta = c(RADAR_LABELS[ok], RADAR_LABELS[ok][1]),
    fill = "toself", fillcolor = fill, line = list(color = line), marker = list(color = line),
    name = if (all(ok)) name else paste0(name, " (", paste(gap, collapse = ", "), ")")
  )
}

build_radar_plot <- function(df, selected_country = NULL, country2 = NULL) {
  values_of <- function(country) unlist(df[df$country == country, RADAR_DIMS])
  wanted    <- function(country) !is.null(country) && country %in% df$country

  p <- plot_ly() %>%
    radar_trace(colMeans(df[, RADAR_DIMS], na.rm = TRUE), "Average of the countries",
                "rgba(0,161,214,0.20)", CYAN)
  if (wanted(selected_country)) {
    p <- radar_trace(p, values_of(selected_country), selected_country, "rgba(0,51,102,0.25)", NAVY)
  }
  if (wanted(country2)) {
    p <- radar_trace(p, values_of(country2), country2, "rgba(232,168,56,0.25)", "#E8A838")
  }

  p %>%
    layout(
      title      = list(text = "Country profile: further out is worse", font = list(color = NAVY)),
      polar      = list(radialaxis = list(visible = TRUE, range = c(0, 10)),
                        angularaxis = list(categoryorder = "array", categoryarray = RADAR_LABELS)),
      showlegend = TRUE,
      legend     = list(orientation = "h", y = -0.15),
      margin     = list(t = 50)
    ) %>%
    plotly_build()
}

# =============================================================================
# SECTION 4 — UI
# =============================================================================

ui <- bslib::page_navbar(
  title = "DRM Risk Intelligence \u2014 LAC",
  fillable = FALSE,    # the page scrolls; otherwise the cards are squeezed into one screen
  header = tags$style(".leaflet-container { background: #EAF0F3; } .legend i { box-shadow: 0 0 0 1px #C5CED3; }"),
  theme = bslib::bs_theme(
    version   = 5,
    primary   = NAVY,
    secondary = CYAN,
    bg        = "#FFFFFF",
    fg        = "#2C2C2C"
  ),

  bslib::nav_panel(
    "Dashboard",

    # Control bar — scenario, country, compare country
    bslib::card(
      class = "overflow-visible",      # lets the menus open beyond the card
      bslib::card_body(
        class = "overflow-visible",
        fluidRow(
          column(4, selectInput("scenario", "Scenario", choices = SCENARIOS, selected = "baseline")),
          column(4, selectInput(
            "country_select", "Country",
            choices  = c("(None)" = "", sort(scores_full$country)),
            selected = ""
          )),
          column(4, selectInput(
            "country2_select", "Compare country",
            choices  = c("(None)" = "", sort(scores_full$country)),
            selected = ""
          ))
        )
      ),
      bslib::card_footer(
        "Screening scores for 27 countries, for comparison only. Data: INFORM Risk Index 2025, INFORM Climate Change,",
        "ThinkHazard!, NOAA NCEI, World Bank and ILO. The scenarios for around 2050 change only flood, drought, malaria and dengue.",
        "Cyclone, earthquake, volcano, vulnerability, coping capacity and population stay at today's level. The change is zero for",
        "four small islands that climate models do not resolve. Antigua and Barbuda has no published projection."
      )
    ),

    # Choropleth map
    bslib::card(
      leafletOutput("map", height = "500px")
    ),

    # Risk matrix scatter + radar chart
    bslib::card(
      bslib::layout_columns(
        col_widths = c(6, 6),
        plotlyOutput("scatter", height = "460px"),
        plotlyOutput("radar",   height = "460px")
      )
    )
  )
)

# =============================================================================
# SECTION 5 — Server
# =============================================================================

server <- function(input, output, session) {

  # --- Reactive: scores of the chosen scenario ---
  scores_reactive <- reactive(scenario_data(scores_full, input$scenario))

  class_palette <- colorFactor(RISK_CLASS_COLOURS, levels = names(RISK_CLASS_COLOURS),
                               ordered = TRUE, na.color = "#BDBDBD")

  # --- Map: initial render ---
  output$map <- renderLeaflet({
    # Country borders from the package instead of a map server: nothing is loaded from outside
    leaflet() %>%
      addPolygons(data = world_sf[!world_sf$iso_a3 %in% study_isos, ], group = "land",
                  fillColor = "white", fillOpacity = 1, color = "#C5CED3", weight = 0.5,
                  options = pathOptions(interactive = FALSE, attribution = "Borders: Natural Earth")) %>%
      addLegend("bottomleft", colors = c(unname(RISK_CLASS_COLOURS), "#BDBDBD", "white"),
                labels = c(names(RISK_CLASS_COLOURS), "No projection", "Not in this study"),
                title = "Risk class", opacity = 0.85) %>%
      setView(lng = -75, lat = 5, zoom = 3)
  })

  # --- Map: update the fill when the scenario changes ---
  observe({
    df       <- scores_reactive()
    df$popup <- popup_text(df)
    joined   <- dplyr::inner_join(world_sf[, c("iso_a3", "label_x", "label_y")], df, by = c("iso_a3" = "iso3"))
    islands  <- sf::st_drop_geometry(joined[joined$iso_a3 %in% SMALL_ISLANDS, ])

    leafletProxy("map", session) %>%
      clearGroup("scores") %>%
      addPolygons(
        data             = joined,
        group            = "scores",
        fillColor        = ~class_palette(class_selected),
        weight           = 0.5,
        color            = "white",
        fillOpacity      = 0.75,
        layerId          = ~iso_a3,
        highlightOptions = highlightOptions(weight = 2, color = NAVY, bringToFront = TRUE),
        popup            = ~popup
      ) %>%
      addCircleMarkers(
        data = islands, group = "scores", lng = ~label_x, lat = ~label_y, radius = 5,
        fillColor = ~class_palette(class_selected), fillOpacity = 0.9,
        color = "white", weight = 1, layerId = ~iso_a3, popup = ~popup
      )
  })

  # --- Map click -> update Country dropdown ---
  select_clicked <- function(clicked_iso) {
    if (!is.null(clicked_iso) && clicked_iso %in% study_isos) {
      updateSelectInput(session, "country_select",
                        selected = scores_full$country[scores_full$iso3 == clicked_iso][1])
    }
  }
  observeEvent(input$map_shape_click,  select_clicked(input$map_shape_click$id))
  observeEvent(input$map_marker_click, select_clicked(input$map_marker_click$id))

  selected_iso <- reactive({
    iso <- scores_full$iso3[scores_full$country == input$country_select]
    if (length(iso) == 1) iso else ""
  })

  # --- Country dropdown -> pan map to the country ---
  observeEvent(input$country_select, {
    req(selected_iso() != "")
    place <- sf::st_drop_geometry(world_sf[world_sf$iso_a3 == selected_iso(), c("label_x", "label_y")])
    leafletProxy("map", session) %>%
      setView(lng = place$label_x[1], lat = place$label_y[1],
              zoom = if (selected_iso() %in% SMALL_ISLANDS) 8 else 5)
  })

  output$scatter <- renderPlotly(build_scatter_plot(scores_reactive(), selected_iso()))

  output$radar <- renderPlotly(
    build_radar_plot(scores_reactive(), input$country_select, input$country2_select)
  )
}

# =============================================================================
# SECTION 6 — App call
# =============================================================================

# The tests set shiny.testmode so that they can source this file without starting the app
if (!isTRUE(getOption("shiny.testmode"))) {
  shinyApp(ui, server)
}
