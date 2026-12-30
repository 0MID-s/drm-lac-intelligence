# R/03_visualise.R
# Visualisation module — DRM LAC Intelligence Platform
# All functions accept the data frame of scores_intermediate.csv and return ggplot2 objects.
# Source this file after sourcing shared/R/viz_utils.R.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(scales)
  library(ggrepel)
  library(rnaturalearth)
  library(rnaturalearthdata)
})

# =============================================================================
# Data loader and shared labels
# =============================================================================

SCENARIO_LABELS <- c(
  baseline   = "Baseline",
  rcp45_2050 = "RCP4.5, 2050",
  rcp85_2050 = "RCP8.5, 2050"
)

RISK_CLASS_COLOURS <- c(
  "Very Low"  = "#DCE9ED",
  "Low"       = unname(RISK_PALETTE["low"]),
  "Medium"    = unname(RISK_PALETTE["medium"]),
  "High"      = unname(RISK_PALETTE["high"]),
  "Very High" = unname(RISK_PALETTE["critical"])
)

REGION_COLOURS <- c(
  "South America"   = DRM_COLOURS$primary,
  "Central America" = DRM_COLOURS$accent,
  "Caribbean"       = DRM_COLOURS$warning
)
REGION_SHAPES <- c("South America" = 21, "Central America" = 24, "Caribbean" = 22)

HAZARD_AXIS <- c(
  hz_tropical_cyclone = "Tropical\ncyclone", hz_flood = "Flood", hz_earthquake = "Earthquake",
  hz_volcano = "Volcano", hz_drought = "Drought"
)

CAPTION_INFORM <- "Data: INFORM Risk Index 2025 v0.7.0"

# INFORM rounds a score to one decimal before it assigns the class, so "Medium from 3.2" and
# "High from 5.1" begin at 3.15 and 5.05 on an unrounded scale
CLASS_LINES <- c(Medium = 3.15, High = 5.05)

#' Load scores data for visualisation
#'
#' @param path character. Path to scores_intermediate.csv.
#' @return A data.frame with all scoring columns for 27 LAC countries.
load_scores <- function(path = here::here("data/processed/scores_intermediate.csv")) {
  readr::read_csv(path, show_col_types = FALSE, na = "") |>
    dplyr::mutate(
      dplyr::across(dplyr::starts_with("risk_class_"),
                    ~ factor(.x, levels = names(RISK_CLASS_COLOURS))),
      sub_region = factor(sub_region, levels = names(REGION_COLOURS))
    )
}

fmt1 <- function(x) ifelse(is.na(x), "no value", formatC(x, format = "f", digits = 1))

check_scenario <- function(scenario) {
  if (!scenario %in% names(SCENARIO_LABELS)) {
    stop("scenario must be one of: ", paste(names(SCENARIO_LABELS), collapse = ", "))
  }
}

# =============================================================================
# Chart 1: Map of the risk class
# =============================================================================

#' Map of the multi-hazard risk class
#'
#' Countries outside the study are light grey. The small islands are drawn as points
#' because their areas are too small to see at this scale.
#'
#' @param scores_df data.frame from load_scores().
#' @param scenario  "baseline", "rcp45_2050" or "rcp85_2050".
#' @return A ggplot2 object.
plot_choropleth_drm <- function(scores_df, scenario = "baseline") {
  check_scenario(scenario)
  risk_col  <- paste0("risk_", scenario)
  class_col <- paste0("risk_class_", scenario)

  sel <- dplyr::transmute(
    scores_df, iso3,
    class = .data[[class_col]],
    label = paste0(country, "\nRisk: ", fmt1(.data[[risk_col]]),
                   ifelse(is.na(.data[[class_col]]), " (no projection)", paste0(" (", .data[[class_col]], ")")))
  )
  map_data <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf") |>
    dplyr::filter(continent %in% c("South America", "North America")) |>
    dplyr::select(name, iso_a3, label_x, label_y) |>
    dplyr::left_join(sel, by = c("iso_a3" = "iso3"))
  islands <- map_data |>
    sf::st_drop_geometry() |>
    dplyr::filter(iso_a3 %in% c("ATG", "BRB", "GRD", "LCA", "VCT", "TTO"))

  ggplot2::ggplot(map_data) +
    suppressWarnings(ggplot2::geom_sf(ggplot2::aes(fill = class, text = label),
                                      colour = "white", linewidth = 0.2)) +
    suppressWarnings(ggplot2::geom_point(
      data = islands, ggplot2::aes(x = label_x, y = label_y, fill = class, text = label),
      shape = 21, size = 3, colour = "white", stroke = 0.4, show.legend = FALSE)) +
    ggplot2::scale_fill_manual(
      values = RISK_CLASS_COLOURS, na.value = "#E3E3E3", name = "Risk class",
      breaks = intersect(names(RISK_CLASS_COLOURS), unique(as.character(sel$class)))
    ) +
    ggplot2::coord_sf(xlim = c(-118, -33), ylim = c(-56, 33), expand = FALSE) +
    theme_drm() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      axis.text        = ggplot2::element_blank(),
      axis.title       = ggplot2::element_blank()
    ) +
    ggplot2::labs(
      title   = paste0("Multi-hazard risk class: ", SCENARIO_LABELS[[scenario]]),
      caption = paste0(CAPTION_INFORM, ", INFORM Climate Change,\nThinkHazard!, NOAA NCEI. Boundaries: Natural Earth. Grey: not in the study")
    )
}

# =============================================================================
# Chart 2: Risk matrix
# =============================================================================

#' Risk matrix: hazard and exposure against vulnerability and lack of coping capacity
#'
#' The vertical axis is the geometric mean of the two INFORM dimensions, so that every
#' point on a dashed line has the same risk value.
#'
#' @param scores_df data.frame from load_scores().
#' @return A ggplot2 object.
plot_risk_matrix_drm <- function(scores_df) {
  df <- dplyr::mutate(scores_df, social = sqrt(vulnerability * lack_coping_capacity))
  curve <- tidyr::expand_grid(limit = unname(CLASS_LINES), x = seq(1.5, 8, by = 0.05)) |>
    dplyr::mutate(y = sqrt(limit^3 / x), limit = factor(limit)) |>
    dplyr::filter(y <= 8)
  tag <- data.frame(x = c(7.98, 2.65), y = c(2.22, 7.35), hjust = c(1, 0),
                    label = c("Medium above this line", "High above this line"))

  ggplot2::ggplot(df, ggplot2::aes(x = hazard_exposure_score, y = social)) +
    ggplot2::geom_line(data = curve, ggplot2::aes(x = x, y = y, group = limit),
                       linetype = "dashed", colour = "#8A949B", linewidth = 0.4) +
    ggplot2::geom_text(data = tag, ggplot2::aes(x = x, y = y, label = label, hjust = hjust),
                       size = 3, colour = "#5B656C") +
    ggplot2::geom_point(ggplot2::aes(fill = sub_region, shape = sub_region),
                        size = 3.4, colour = "white", stroke = 0.4) +
    ggrepel::geom_text_repel(ggplot2::aes(label = country), size = 3, colour = DRM_COLOURS$text,
                             max.overlaps = Inf, seed = 1, segment.colour = "#B5BDC2", segment.size = 0.3) +
    ggplot2::scale_fill_manual(values = REGION_COLOURS, name = "Region") +
    ggplot2::scale_shape_manual(values = REGION_SHAPES, name = "Region") +
    ggplot2::scale_x_continuous(limits = c(1.5, 8), breaks = 2:8) +
    ggplot2::scale_y_continuous(limits = c(1.5, 8), breaks = 2:8) +
    ggplot2::labs(
      title    = "Similar hazard, very different risk",
      subtitle = "Baseline. Dashed lines: limits of the INFORM risk classes",
      x        = "Hazard and exposure, five hazards (0 to 10)",
      y        = "Vulnerability and lack of coping capacity (0 to 10)",
      caption  = paste0(CAPTION_INFORM, ", ThinkHazard!, NOAA NCEI")
    ) +
    theme_drm()
}

# =============================================================================
# Chart 3: Radar chart
# =============================================================================

#' Polar coordinates that draw straight lines, so that a radar polygon closes correctly
coord_radar <- function() {
  ggplot2::ggproto("CoordRadar", ggplot2::coord_polar(clip = "off"), is_linear = function(coord) TRUE)
}

#' Radar chart: profile of selected countries
#'
#' All axes point the same way: further out is worse. The two readiness indices are
#' therefore shown as shortfalls (10 minus the score). An axis without data is skipped
#' and the caption says so.
#'
#' @param scores_df data.frame from load_scores().
#' @param countries character vector or NULL (all countries).
#' @return A ggplot2 object.
plot_radar_drm <- function(scores_df, countries = NULL) {
  if (!is.null(countries)) scores_df <- dplyr::filter(scores_df, country %in% countries)
  dims <- c("Hazard and\nexposure", "Vulnerability", "Lack of coping\ncapacity",
            "Early-warning\nshortfall", "Recovery\nshortfall")

  long <- scores_df |>
    dplyr::transmute(
      country,
      d1 = hazard_exposure_score, d2 = vulnerability, d3 = lack_coping_capacity,
      d4 = 10 - ews_enablers_score, d5 = 10 - recovery_readiness_score
    ) |>
    tidyr::pivot_longer(-country, names_to = "dimension", values_to = "value") |>
    dplyr::mutate(dimension = factor(dims[as.integer(sub("d", "", dimension))], levels = dims))
  skipped <- unique(as.character(long$country[is.na(long$value)]))
  long <- dplyr::filter(long, !is.na(value))

  note <- "Centre = 0, outer ring = 10. Further out is worse on every axis"
  if (length(skipped) > 0) {
    note <- paste0(note, ". No early-warning value (no E-1 score): ", paste(skipped, collapse = ", "))
  }

  ggplot2::ggplot(long, ggplot2::aes(x = dimension, y = value, group = country, colour = country)) +
    ggplot2::geom_polygon(fill = NA, linewidth = 0.9) +
    ggplot2::geom_point(size = 2) +
    coord_radar() +
    ggplot2::scale_y_continuous(limits = c(0, 10), breaks = c(2.5, 5, 7.5, 10),
                                expand = c(0, 0)) +
    ggplot2::scale_colour_manual(
      values = unname(c(DRM_COLOURS$danger, DRM_COLOURS$primary, DRM_COLOURS$warning, DRM_COLOURS$accent,
                        "#6C5B7B", "#5B8C5A"))[seq_len(max(1, dplyr::n_distinct(long$country)))],
      name = NULL) +
    theme_drm_polar() +
    ggplot2::theme(plot.margin = ggplot2::margin(8, 30, 8, 30)) +
    ggplot2::labs(title = "Country profiles", caption = note)
}

# =============================================================================
# Chart 4: Hazard profile
# =============================================================================

#' Heatmap: the five hazard scores of each country
#'
#' The scores are not shares of a total and cannot be stacked, so each has its own cell.
#'
#' @param scores_df data.frame from load_scores().
#' @return A ggplot2 object.
plot_hazard_heatmap_drm <- function(scores_df) {
  long <- scores_df |>
    dplyr::mutate(country = stats::reorder(country, hazard_exposure_score)) |>
    dplyr::select(country, dplyr::all_of(names(HAZARD_AXIS))) |>
    tidyr::pivot_longer(-country, names_to = "hazard", values_to = "score") |>
    dplyr::mutate(hazard = factor(HAZARD_AXIS[hazard], levels = HAZARD_AXIS))

  ggplot2::ggplot(long, ggplot2::aes(x = hazard, y = country, fill = score)) +
    suppressWarnings(ggplot2::geom_tile(
      ggplot2::aes(text = paste0(country, "\n", gsub("\n", " ", hazard), ": ", fmt1(score))),
      colour = DRM_COLOURS$background, linewidth = 0.8)) +
    ggplot2::geom_text(ggplot2::aes(label = fmt1(score), colour = score > 4.5), size = 3, show.legend = FALSE) +
    ggplot2::scale_fill_gradient(low = "#EAF1F5", high = DRM_COLOURS$primary, limits = c(0, 10),
                                 name = "Score (0 to 10)") +
    ggplot2::scale_colour_manual(values = c(`FALSE` = DRM_COLOURS$text, `TRUE` = "white"), guide = "none") +
    ggplot2::scale_x_discrete(position = "top") +
    ggplot2::labs(
      title    = "Hazard and exposure scores by country",
      subtitle = "Ordered by the combined score. 10 = highest",
      x = NULL, y = NULL,
      caption = paste0(CAPTION_INFORM, "; volcano: ThinkHazard! classes and NOAA NCEI records")
    ) +
    theme_drm() +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank())
}

# =============================================================================
# Chart 5: Early-warning enablers
# =============================================================================

#' Dumbbell chart: national strategy score and communication reach
#'
#' @param scores_df data.frame from load_scores().
#' @return A ggplot2 object.
plot_ews_dumbbell_drm <- function(scores_df) {
  df <- scores_df |>
    dplyr::arrange(!is.na(ews_strategy), ews_strategy, ews_reach) |>
    dplyr::mutate(country = factor(country, levels = country))
  points <- df |>
    dplyr::select(country, `Strategy score (E-1)` = ews_strategy, `Communication reach` = ews_reach) |>
    tidyr::pivot_longer(-country, names_to = "part", values_to = "score") |>
    dplyr::mutate(part = factor(part, levels = c("Strategy score (E-1)", "Communication reach")))

  ggplot2::ggplot(df) +
    ggplot2::geom_segment(
      data = dplyr::filter(df, !is.na(ews_strategy)),
      ggplot2::aes(x = ews_strategy, xend = ews_reach, y = country, yend = country),
      colour = "#B5BDC2", linewidth = 1) +
    suppressWarnings(ggplot2::geom_point(
      data = dplyr::filter(points, !is.na(score)),
      ggplot2::aes(x = score, y = country, colour = part, shape = part,
                   text = paste0(country, "\n", part, ": ", fmt1(score))),
      size = 3)) +
    ggplot2::geom_label(data = dplyr::filter(df, is.na(ews_strategy)),
                        ggplot2::aes(x = 0, y = country, label = "no E-1 score"),
                        size = 2.9, hjust = 0, colour = "#5B656C", fill = DRM_COLOURS$background,
                        linewidth = 0) +
    ggplot2::scale_y_discrete(limits = levels(df$country)) +
    ggplot2::scale_colour_manual(values = c(DRM_COLOURS$danger, DRM_COLOURS$accent), name = NULL) +
    ggplot2::scale_shape_manual(values = c(16, 17), name = NULL) +
    ggplot2::scale_x_continuous(limits = c(0, 10), breaks = seq(0, 10, 2.5)) +
    ggplot2::labs(
      title    = "Early-warning enablers: strategy varies far more than reach",
      subtitle = "10 = best. Monitoring, forecasting and response are not measured",
      x = "Score (0 to 10)", y = NULL,
      caption = "Data: Sendai Framework Monitor E-1 as held in INFORM 2025; World Bank WDI"
    ) +
    theme_drm()
}

# =============================================================================
# Chart 6: Change by 2050
# =============================================================================

#' Baseline risk and risk in 2050 under two emission scenarios
#'
#' @param scores_df data.frame from load_scores().
#' @return A ggplot2 object.
plot_scenario_change_drm <- function(scores_df) {
  df <- dplyr::mutate(scores_df, country = stats::reorder(country, risk_baseline))
  points <- df |>
    dplyr::select(country, risk_baseline, risk_rcp45_2050, risk_rcp85_2050) |>
    tidyr::pivot_longer(-country, names_to = "scenario", values_to = "risk") |>
    dplyr::mutate(scenario = factor(SCENARIO_LABELS[sub("^risk_", "", scenario)], levels = SCENARIO_LABELS)) |>
    dplyr::filter(!is.na(risk))

  ggplot2::ggplot(df) +
    ggplot2::geom_vline(xintercept = unname(CLASS_LINES), linetype = "dashed", colour = "#8A949B", linewidth = 0.4) +
    ggplot2::geom_segment(
      data = dplyr::filter(df, !is.na(risk_rcp85_2050)),
      ggplot2::aes(x = risk_baseline, xend = pmax(risk_rcp85_2050, risk_rcp45_2050),
                   y = country, yend = country),
      colour = "#B5BDC2", linewidth = 1) +
    suppressWarnings(ggplot2::geom_point(
      data = points,
      ggplot2::aes(x = risk, y = country, colour = scenario, shape = scenario,
                   text = paste0(country, "\n", scenario, ": ", formatC(risk, format = "f", digits = 2))),
      size = 2.6)) +
    ggplot2::geom_label(data = dplyr::filter(df, is.na(risk_rcp85_2050)),
                        ggplot2::aes(x = 3.3, y = country, label = "no projection published"),
                        size = 2.9, hjust = 0, colour = "#5B656C", fill = DRM_COLOURS$background,
                        linewidth = 0) +
    ggplot2::scale_y_discrete(limits = levels(df$country)) +
    ggplot2::scale_colour_manual(values = c(DRM_COLOURS$primary, DRM_COLOURS$warning, DRM_COLOURS$danger), name = NULL) +
    ggplot2::scale_shape_manual(values = c(16, 15, 17), name = NULL) +
    ggplot2::scale_x_continuous(limits = c(2, 7.5), breaks = 2:7) +
    ggplot2::labs(
      title    = "The projected change to 2050 is small next to today's differences",
      subtitle = paste0("The change covers flood, drought, malaria and dengue, not cyclone wind.\n",
                        "Dashed lines: Medium from 3.2, High from 5.1"),
      x = "Multi-hazard risk (0 to 10)", y = NULL,
      caption = paste0(CAPTION_INFORM, "; change: INFORM Climate Change (Marzi, 2024), constant population")
    ) +
    theme_drm()
}

# =============================================================================
# Chart 7: Insurance and risk
# =============================================================================

#' Non-life insurance premiums against multi-hazard risk
#'
#' @param scores_df data.frame from load_scores().
#' @return A ggplot2 object.
plot_insurance_drm <- function(scores_df) {
  df <- dplyr::mutate(scores_df, pool = ifelse(ccrif_member, "CCRIF SPC member", "Not a member"))
  ggplot2::ggplot(df, ggplot2::aes(x = risk_baseline, y = nonlife_premium_pct_gdp)) +
    ggplot2::geom_point(ggplot2::aes(fill = pool, shape = pool), size = 3.4, colour = DRM_COLOURS$primary) +
    ggrepel::geom_text_repel(ggplot2::aes(label = country), size = 3, colour = DRM_COLOURS$text,
                             max.overlaps = Inf, seed = 1, segment.colour = "#B5BDC2", segment.size = 0.3) +
    ggplot2::scale_fill_manual(values = c("CCRIF SPC member" = DRM_COLOURS$primary, "Not a member" = "white"), name = NULL) +
    ggplot2::scale_shape_manual(values = c("CCRIF SPC member" = 21, "Not a member" = 21), name = NULL) +
    ggplot2::scale_x_continuous(limits = c(2, 7.2), breaks = 2:7) +
    ggplot2::scale_y_continuous(limits = c(0, 5.5), breaks = 0:5) +
    ggplot2::labs(
      title    = "Countries with higher risk tend to have less insurance",
      subtitle = "Premiums for all non-life insurance, latest year available (2017 to 2020)",
      x = "Multi-hazard risk, baseline (0 to 10)", y = "Premiums, % of GDP",
      caption = "Data: World Bank Global Financial Development Database (Swiss Re sigma); CCRIF SPC member list"
    ) +
    theme_drm()
}

# =============================================================================
# Chart 8: Mangroves
# =============================================================================

#' Mangrove area in 2025 and net change since 2010
#'
#' @param scores_df data.frame from load_scores().
#' @return A ggplot2 object.
plot_nbs_drm <- function(scores_df) {
  df <- scores_df |>
    dplyr::filter(mangroves_mapped) |>
    dplyr::mutate(
      country = stats::reorder(country, mangrove_ha_2025),
      change = dplyr::case_when(
        !mangrove_change_clear ~ "No clear change",
        mangrove_change_pct < 0 ~ "Loss", TRUE ~ "Gain"),
      change = factor(change, levels = c("Loss", "No clear change", "Gain")),
      label = paste0(scales::comma(mangrove_ha_2025, accuracy = 1), " ha",
                     ifelse(mangrove_change_clear, sprintf(" (%+.0f%%)", mangrove_change_pct), ""))
    )
  ggplot2::ggplot(df, ggplot2::aes(x = mangrove_ha_2025, y = country)) +
    ggplot2::geom_segment(ggplot2::aes(x = 10, xend = mangrove_ha_2025, yend = country),
                          colour = "#C9D3D9", linewidth = 0.7) +
    suppressWarnings(ggplot2::geom_point(
      ggplot2::aes(colour = change, shape = change, text = paste0(country, "\n", label)), size = 3)) +
    ggplot2::geom_text(ggplot2::aes(x = mangrove_ha_2025 * 1.45, label = label), size = 2.9, hjust = 0,
                       colour = DRM_COLOURS$text) +
    ggplot2::scale_x_log10(limits = c(10, 3e7), breaks = 10^(1:6), labels = scales::comma) +
    ggplot2::scale_colour_manual(values = c("Loss" = DRM_COLOURS$danger, "No clear change" = DRM_COLOURS$accent,
                                            "Gain" = "#2E7D32"), name = "Net change 2010 to 2025", drop = TRUE) +
    ggplot2::scale_shape_manual(values = c("Loss" = 17, "No clear change" = 16, "Gain" = 15),
                                name = "Net change 2010 to 2025", drop = TRUE) +
    ggplot2::labs(
      title    = "Mangrove area in 2025",
      subtitle = "Logarithmic scale. A change is shown only if the published intervals of the two years do not overlap",
      x = "Hectares", y = NULL,
      caption = "Data: Global Mangrove Watch v4.1.12, area corrected"
    ) +
    theme_drm() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}
