here::i_am("drm-lac-intelligence.Rproj")
library(testthat)

# These tests read the committed files. A missing file is a failure, not a skip.

LAC_ISO3 <- c(
  "ARG", "BOL", "BRA", "CHL", "COL", "ECU", "GUY", "PER", "SUR", "VEN",
  "BLZ", "CRI", "GTM", "HND", "MEX", "NIC", "PAN", "SLV",
  "ATG", "BRB", "DOM", "GRD", "HTI", "JAM", "LCA", "TTO", "VCT"
)

read_file <- function(path) read.csv(here::here(path), stringsAsFactors = FALSE, na.strings = "")
raw    <- function(name) read_file(file.path("data/raw", name))
master <- read_file("data/processed/lac_master.csv")
value  <- function(df, iso, col) df[[col]][df$iso3 == iso]

# ── DATA-01: every raw file is present, complete and has a source ─────────────

ONE_ROW_FILES <- c("countries_lac.csv", "inform_lac.csv", "inform_update_lac.csv", "inform_cc_lac.csv", "thinkhazard_lac.csv",
                   "volcano_lac.csv", "gmw_lac.csv", "social_protection_lac.csv")

test_that("DATA-01: each raw file has the 27 countries exactly once", {
  for (f in ONE_ROW_FILES) expect_identical(sort(raw(f)$iso3), sort(LAC_ISO3), info = f)
  wb <- raw("worldbank_lac.csv")
  expect_false(any(duplicated(wb[c("iso3", "variable")])))
  expect_true(all(table(wb$variable) == 27))
})

test_that("DATA-01: every raw file is listed in SOURCES.csv with address, licence and date", {
  src <- raw("SOURCES.csv")
  expect_false(anyNA(src[c("publisher", "title", "edition", "url", "licence", "licence_url", "retrieved")]))
  used <- unlist(strsplit(src$used_in, "; "))
  files <- setdiff(list.files(here::here("data/raw"), pattern = "\\.csv$"), "SOURCES.csv")
  expect_setequal(used, files)
})

test_that("DATA-01: no synthetic or hand-typed table is left in the pipeline", {
  code <- unlist(lapply(c("R/01_fetch.R", "R/02_validate.R", "R/03_score.R"),
                        function(f) readLines(here::here(f))))
  expect_false(any(grepl("synthetic|make_emdat|_CONSTANTS|is_synth", code, ignore.case = TRUE)))
  expect_false(file.exists(here::here("data/raw/emdat_lac.csv")))
})

# ── DATA-02: published values, read by hand from the source files ─────────────

test_that("DATA-02: INFORM Risk Index 2025 values match the workbook", {
  d <- raw("inform_lac.csv")
  expect_equal(value(d, "HTI", "vulnerability"), 6.7)
  expect_equal(value(d, "HTI", "lack_coping_capacity"), 7.3)
  expect_equal(value(d, "HTI", "inform_risk"), 7.2)
  expect_equal(value(d, "MEX", "hz_tropical_cyclone"), 7.1)
  expect_equal(value(d, "CHL", "hz_earthquake"), 9.6)
  expect_equal(value(d, "CRI", "sendai_e1_score"), 0.9225)
  expect_setequal(d$iso3[is.na(d$sendai_e1_score)], c("BRA", "SUR", "VEN", "BLZ", "HND", "NIC", "DOM"))
})

test_that("DATA-02: newer INFORM values match the files of 7 December 2026", {
  d <- raw("inform_update_lac.csv")
  expect_true(all(d$year == 2025))
  expect_equal(value(d, "HTI", "vulnerability"), 8.3)
  expect_equal(value(d, "NIC", "vulnerability"), 3.1)
  expect_equal(value(d, "NIC", "lack_coping_capacity"), 6.4)
  expect_equal(value(d, "BRA", "sendai_e1_score"), 1)
  expect_equal(value(d, "BOL", "sendai_e1_score"), 0.5208)
  expect_setequal(d$iso3[is.na(d$sendai_e1_score)], c("SUR", "VEN", "BLZ", "HND", "NIC", "DOM"))
})

test_that("DATA-02: the E-1 score is told from INFORM's rescaled value in any order", {
  fetch <- new.env()
  sys.source(here::here("R/01_fetch.R"), envir = fetch)
  expect_equal(fetch$pick_e1_score(c(2.9, 0.75)), 0.75)
  expect_equal(fetch$pick_e1_score(c(0.75, 2.9)), 0.75)
  expect_equal(fetch$pick_e1_score(c(0, 1)), 1)
  expect_equal(fetch$pick_e1_score(c(0.9, 0.925)), 0.925)
  expect_error(fetch$pick_e1_score(c(0.5, 0.6)), "not recognised")
  expect_error(fetch$pick_e1_score(0.5), "not recognised")
})

test_that("DATA-02: INFORM Climate Change values match the workbook; Antigua and Barbuda is absent", {
  d <- raw("inform_cc_lac.csv")
  expect_equal(unlist(d[d$iso3 == "GUY", -1], use.names = FALSE), c(3.0, 3.3, 3.7))
  expect_equal(unlist(d[d$iso3 == "NIC", -1], use.names = FALSE), c(3.7, 4.4, 4.5))
  expect_identical(d$iso3[is.na(d$ha_baseline)], "ATG")
})

# ── DATA-03: volcanic hazard ──────────────────────────────────────────────────

test_that("DATA-03: ThinkHazard! volcano levels and NOAA records match the services", {
  th <- raw("thinkhazard_lac.csv")
  expect_identical(value(th, "SLV", "volcano"), "HIG")
  expect_identical(value(th, "LCA", "volcano"), "MED")
  expect_identical(value(th, "GRD", "volcano"), "LOW")
  expect_identical(value(th, "VCT", "volcano"), "no-data")
  v <- raw("volcano_lac.csv")
  expect_equal(value(v, "VCT", "max_vei"), 4)
  expect_equal(value(v, "TTO", "n_volcanoes"), 0)      # Piparo is a mud volcano
  expect_equal(value(v, "TTO", "n_mud_volcanoes"), 1)
})

# ── DATA-04: mangroves ────────────────────────────────────────────────────────

test_that("DATA-04: mangrove areas match Global Mangrove Watch v4.1.12", {
  d <- raw("gmw_lac.csv")
  expect_equal(value(d, "BRA", "mangrove_ha_2025"), 1077056.8)
  expect_equal(value(d, "SUR", "mangrove_ha_2025"), 73564.6)
  expect_setequal(d$iso3[!d$mangroves_mapped], c("ARG", "BOL", "CHL"))
  expect_true(all(is.na(d$mangrove_ha_2025) == !d$mangroves_mapped))
})

# ── DATA-05: World Bank and ILO values carry their year ───────────────────────

test_that("DATA-05: World Bank and ILO values carry year and indicator code", {
  wb <- raw("worldbank_lac.csv")
  expect_false(anyNA(wb[c("value", "year", "indicator_code", "indicator_name")]))
  expect_true(all(wb$year >= 2010 & wb$year <= 2026))
  s <- raw("social_protection_lac.csv")
  expect_false(anyNA(s[c("social_protection_pct", "year")]))
  expect_equal(value(s, "HTI", "social_protection_pct"), 6.6)
})

# ── DATA-06: the master file is a pure join of the raw files ──────────────────

test_that("DATA-06: rebuilding lac_master.csv from data/raw gives the committed file", {
  env <- new.env()
  suppressMessages(sys.source(here::here("R/02_validate.R"), envir = env))
  tmp <- tempfile(fileext = ".csv")
  readr::write_csv(env$build_master(), tmp, na = "")
  expect_identical(readLines(tmp), readLines(here::here("data/processed/lac_master.csv")))
})

test_that("DATA-06: validation stops on a missing country, a bad value and a missing file", {
  env <- new.env()
  suppressMessages(sys.source(here::here("R/02_validate.R"), envir = env))
  copy_raw <- function() {
    d <- tempfile("raw"); dir.create(d)
    file.copy(list.files(here::here("data/raw"), pattern = "\\.csv$", full.names = TRUE), d)
    d
  }
  d <- copy_raw(); f <- file.path(d, "inform_lac.csv"); x <- readLines(f)
  writeLines(x[-2], f);                          expect_error(env$build_master(d), "VALIDATION FAILED")
  writeLines(sub("^ARG,3,", "ARG,30,", x), f);   expect_error(env$build_master(d), "VALIDATION FAILED")
  unlink(f);                                     expect_error(env$build_master(d), "VALIDATION FAILED")
})

test_that("DATA-07: 27 countries in three UN regions; SIDS flag follows the UN list", {
  expect_identical(master$iso3, LAC_ISO3)
  expect_setequal(unique(master$sub_region), c("South America", "Central America", "Caribbean"))
  expect_setequal(master$iso3[master$sids],
                  c("ATG", "BRB", "BLZ", "DOM", "GRD", "GUY", "HTI", "JAM", "LCA", "SUR", "TTO", "VCT"))
  expect_setequal(master$iso3[master$ccrif_member],
                  c("ATG", "BRB", "BLZ", "GRD", "GTM", "HTI", "JAM", "NIC", "PAN", "HND", "LCA", "TTO", "VCT"))
})
