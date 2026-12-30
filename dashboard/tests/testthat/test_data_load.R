library(testthat)

# Paths relative to this file: test_file() sets the working directory to its folder
options(shiny.testmode = TRUE)
source("../../app.R", chdir = TRUE)

test_that("the dashboard reads 27 countries", {
  expect_equal(nrow(scores_full), 27)
  expect_equal(length(study_isos), 27)
})

test_that("the dashboard copy is identical to the scoring output", {
  expect_identical(readLines("../../data/scores_intermediate.csv"),
                   readLines("../../../data/processed/scores_intermediate.csv"))
})

test_that("scenario_data() picks the columns of the chosen scenario", {
  d <- scenario_data(scores_full, "rcp45_2050")
  expect_equal(d$risk_selected, scores_full$risk_rcp45_2050)
  expect_equal(d$hazard_selected, scores_full$hazard_exposure_rcp45_2050)
  expect_equal(as.character(d$class_selected), scores_full$risk_class_rcp45_2050)
})

test_that("a year without data cannot be chosen", {
  expect_false(any(grepl("2030", SCENARIOS)))
  expect_error(scenario_data(scores_full, "rcp45_2030"), "unknown scenario")
})

test_that("popups state a missing projection and a missing E-1 score", {
  txt <- popup_text(scenario_data(scores_full, "rcp85_2050"))
  expect_match(txt[scores_full$iso3 == "ATG"], "no projection published")
  expect_match(txt[scores_full$iso3 == "HND"], "no E-1 score")
  expect_false(any(grepl("NA", txt)))
})
