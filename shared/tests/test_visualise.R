# shared/tests/test_visualise.R
# Tests for R/03_visualise.R. They run on the committed scores and check what each chart
# shows, not only that a chart is returned.

library(testthat)
library(here)
here::i_am("drm-lac-intelligence.Rproj")
source(here::here("shared/R/viz_utils.R"))
source(here::here("R/03_visualise.R"))

scores <- load_scores()
layer  <- function(p, i) suppressWarnings(ggplot2::layer_data(p, i))
y_order <- function(p) suppressWarnings(ggplot2::ggplot_build(p))$layout$panel_params[[1]]$y$get_labels()

test_that("load_scores returns 27 countries with ordered risk classes", {
  expect_equal(nrow(scores), 27)
  expect_identical(levels(scores$risk_class_baseline), names(RISK_CLASS_COLOURS))
  expect_false(anyNA(scores$risk_class_baseline))
  expect_false(anyNA(scores$sub_region))
})

test_that("map: all 27 countries are matched to a polygon, 26 of them in the scenarios", {
  expect_equal(sum(!is.na(plot_choropleth_drm(scores)$data$class)), 27)
  for (s in c("rcp45_2050", "rcp85_2050")) {
    p <- plot_choropleth_drm(scores, s)
    expect_equal(sum(!is.na(p$data$class)), 26)
    expect_match(p$labels$subtitle, "No projection published: Antigua and Barbuda")
  }
  expect_no_error(layer(plot_choropleth_drm(scores), 1))
})

test_that("map: a scenario or year without data is refused", {
  expect_error(plot_choropleth_drm(scores, "rcp45_2030"), "scenario must be one of")
  expect_error(plot_choropleth_drm(scores, "baseline_2050"), "scenario must be one of")
})

test_that("risk matrix: a point lies above a class line exactly when it has that class", {
  p <- plot_risk_matrix_drm(scores)
  d <- p$data
  above <- function(line) d$social >= sqrt(CLASS_LINES[[line]]^3 / d$hazard_exposure_score)
  expect_identical(above("High"), d$risk_class_baseline %in% c("High", "Very High"))
  expect_identical(above("Medium"), !d$risk_class_baseline %in% c("Low", "Very Low"))
  expect_equal(nrow(layer(p, 3)), 27)
})

test_that("radar: readiness is shown as a shortfall and polygons close with straight lines", {
  p <- plot_radar_drm(scores, c("Haiti", "Honduras"))
  d <- p$data
  hti <- scores[scores$iso3 == "HTI", ]
  shown <- function(name) d$value[d$country == "Haiti" & grepl(name, d$dimension)]
  expect_equal(shown("Recovery"), 10 - hti$recovery_readiness_score)
  expect_equal(shown("Early-warning"), 10 - hti$ews_enablers_score)
  expect_equal(shown("Hazard"), hti$hazard_exposure_score)
  # Honduras has no E-1 score: the axis is left out and the chart says so
  expect_equal(sum(d$country == "Honduras"), 4)
  expect_match(p$labels$caption, "Honduras")
  expect_true(p$coordinates$is_linear())
  expect_no_error(layer(p, 1))
})

test_that("hazard chart: 27 countries by five hazards, ordered by the combined score", {
  p <- plot_hazard_heatmap_drm(scores)
  expect_equal(nrow(layer(p, 1)), 27 * 5)
  expect_identical(y_order(p), scores$country[order(scores$hazard_exposure_score)])
  mex <- p$data[p$data$country == "Mexico" & grepl("Tropical", p$data$hazard), ]
  expect_equal(mex$score, scores$hz_tropical_cyclone[scores$iso3 == "MEX"])
})

test_that("early-warning chart: countries without an E-1 score are labelled, not drawn as zero", {
  p <- plot_ews_dumbbell_drm(scores)
  no_e1 <- scores$country[is.na(scores$ews_strategy)]
  expect_length(no_e1, 7)
  expect_setequal(head(y_order(p), 7), no_e1)
  expect_equal(nrow(layer(p, 2)), 27 + 20)   # 27 reach points, 20 strategy points
  expect_equal(nrow(layer(p, 3)), 7)
})

test_that("scenario chart: ordered by baseline risk; a missing projection is labelled", {
  p <- plot_scenario_change_drm(scores)
  expect_identical(y_order(p), scores$country[order(scores$risk_baseline)])
  expect_equal(nrow(layer(p, 3)), 27 + 26 + 26)
  expect_equal(nrow(layer(p, 4)), 1)
})

test_that("insurance chart shows all countries and the CCRIF members", {
  p <- plot_insurance_drm(scores)
  expect_equal(nrow(layer(p, 1)), 27)
  expect_equal(sum(p$data$pool == "CCRIF SPC member"), 13)
})

test_that("mangrove chart: 24 countries, a change only where the published intervals do not overlap", {
  p <- plot_nbs_drm(scores)
  expect_equal(nrow(p$data), 24)
  expect_false(any(c("ARG", "BOL", "CHL") %in% p$data$iso3))
  expect_setequal(p$data$iso3[p$data$change != "No clear change"], c("SUR", "GRD", "VCT"))
  expect_true(all(p$data$mangrove_change_pct[p$data$change == "Loss"] < -15))
})
