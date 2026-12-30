library(testthat)
library(here)
here::i_am("drm-lac-intelligence.Rproj")

# ── Directory structure (FOUND-02) ─────────────────────────────────────────
test_that("required directory R/ exists", {
  expect_true(dir.exists(here::here("R")))
})

test_that("required directory data/raw/ exists", {
  expect_true(dir.exists(here::here("data/raw")))
})

test_that("required directory data/processed/ exists", {
  expect_true(dir.exists(here::here("data/processed")))
})

test_that("required directory report/ exists", {
  expect_true(dir.exists(here::here("report")))
})

test_that("required directory shared/R/ exists", {
  expect_true(dir.exists(here::here("shared/R")))
})

test_that("required directory shared/tests/ exists", {
  expect_true(dir.exists(here::here("shared/tests")))
})

# ── country_scores.csv existence (FOUND-04) ────────────────────────────────
test_that("country_scores.csv exists in data/processed/", {
  expect_true(file.exists(here::here("data/processed/country_scores.csv")))
})

# ── country_scores.csv schema (FOUND-04) ───────────────────────────────────
test_that("country_scores.csv has the identifier columns", {
  data <- readr::read_csv(here::here("data/processed/country_scores.csv"), show_col_types = FALSE)
  expect_true(all(c("country", "iso3", "sub_region") %in% names(data)))
})

# One baseline and two 2050 scenarios. There is no 2030 column: no source covers that year.
test_that("country_scores.csv has a risk value and a class for each scenario", {
  data <- readr::read_csv(here::here("data/processed/country_scores.csv"), show_col_types = FALSE)
  s <- c("baseline", "rcp45_2050", "rcp85_2050")
  expect_true(all(c(paste0("risk_", s), paste0("risk_class_", s)) %in% names(data)))
  expect_false(any(grepl("2030", names(data))))
})

# ── renv.lock existence (PROF-03) ──────────────────────────────────────────
test_that("renv.lock exists at repo root", {
  expect_true(file.exists(here::here("renv.lock")))
})
