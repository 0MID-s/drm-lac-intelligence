# R/02_validate.R — Data validation and quality checks
# Run from repo root: Rscript R/02_validate.R
# Reads: data/raw/*.csv | Writes: data/processed/lac_master.csv
#
# Any failed check stops the script. Gaps that exist in a source stay NA and are reported.

library(here)
here::i_am("drm-lac-intelligence.Rproj")
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
})

# ── Constants ──────────────────────────────────────────────────────────────────

LAC_ISO3 <- c(
  "ARG", "BOL", "BRA", "CHL", "COL", "ECU", "GUY", "PER", "SUR", "VEN",
  "BLZ", "CRI", "GTM", "HND", "MEX", "NIC", "PAN", "SLV",
  "ATG", "BRB", "DOM", "GRD", "HTI", "JAM", "LCA", "TTO", "VCT"
)

# ── Validation helpers ─────────────────────────────────────────────────────────

fail <- function(...) stop("VALIDATION FAILED: ", ..., call. = FALSE)

#' Read one raw file; stop if it, a column or a country is missing
read_raw <- function(name, required_cols, dir = here::here("data/raw")) {
  path <- file.path(dir, name)
  if (!file.exists(path)) fail(name, " not found; run Rscript R/01_fetch.R --refresh")
  df <- readr::read_csv(path, show_col_types = FALSE, na = "")
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0) fail(name, " lacks columns: ", paste(missing_cols, collapse = ", "))
  if (!setequal(unique(df$iso3), LAC_ISO3)) fail(name, " does not cover exactly the 27 countries")
  df
}

#' Stop if a value lies outside the range that the source defines
check_range <- function(df, cols, lo, hi, allow_na = FALSE) {
  for (col in cols) {
    x <- df[[col]]
    if (!is.numeric(x)) fail(col, " is not numeric")
    if (!allow_na && anyNA(x)) fail(col, " has gaps for: ", paste(df$iso3[is.na(x)], collapse = ", "))
    if (any(x < lo | x > hi, na.rm = TRUE)) fail(col, " has values outside ", lo, " to ", hi)
  }
  invisible(df)
}

# ── Read, check and join ───────────────────────────────────────────────────────

build_master <- function(dir = here::here("data/raw")) {
  countries <- read_raw("countries_lac.csv", c("iso3", "country", "sub_region", "sids", "ccrif_member"), dir)
  if (anyNA(countries)) fail("countries_lac.csv has gaps")

  inform <- read_raw("inform_lac.csv", c(
    "iso3", "inform_risk", "inform_risk_class", "inform_hazard_exposure", "hz_earthquake",
    "hz_river_flood", "hz_coastal_flood", "hz_tropical_cyclone", "hz_drought", "vulnerability",
    "lack_coping_capacity", "sendai_e1_score"), dir)
  check_range(inform, c("inform_risk", "inform_hazard_exposure", "hz_earthquake", "hz_river_flood",
                        "hz_coastal_flood", "hz_tropical_cyclone", "hz_drought", "vulnerability",
                        "lack_coping_capacity"), 0, 10)
  check_range(inform, "sendai_e1_score", 0, 1, allow_na = TRUE)

  inform_update <- read_raw("inform_update_lac.csv", c(
    "iso3", "vulnerability", "lack_coping_capacity", "sendai_e1_score"), dir)
  check_range(inform_update, c("vulnerability", "lack_coping_capacity"), 0, 10)
  check_range(inform_update, "sendai_e1_score", 0, 1, allow_na = TRUE)

  inform_cc <- read_raw("inform_cc_lac.csv", c(
    "iso3", "ha_baseline", "ha_rcp45_2050_const_pop", "ha_rcp85_2050_const_pop"), dir)
  check_range(inform_cc, setdiff(names(inform_cc), "iso3"), 0, 10, allow_na = TRUE)

  thinkhazard <- read_raw("thinkhazard_lac.csv", c("iso3", "volcano"), dir)
  if (!all(thinkhazard$volcano %in% c("HIG", "MED", "LOW", "VLO", "no-data"))) {
    fail("thinkhazard_lac.csv has an unknown volcano level")
  }
  volcano <- read_raw("volcano_lac.csv", c("iso3", "n_volcanoes", "max_vei"), dir)
  check_range(volcano, "n_volcanoes", 0, 500)
  check_range(volcano, "max_vei", 0, 8, allow_na = TRUE)

  gmw <- read_raw("gmw_lac.csv", c(
    "iso3", "mangroves_mapped", "mangrove_ha_2010", "mangrove_ha_2025",
    "mangrove_lo95_2010", "mangrove_hi95_2010", "mangrove_lo95_2025", "mangrove_hi95_2025"), dir)
  if (!identical(gmw$mangroves_mapped, !is.na(gmw$mangrove_ha_2025))) {
    fail("gmw_lac.csv: area and mapped flag disagree")
  }

  social <- read_raw("social_protection_lac.csv", c("iso3", "social_protection_pct", "year"), dir)
  check_range(social, "social_protection_pct", 0, 100)

  wb_long <- read_raw("worldbank_lac.csv", c("iso3", "variable", "value", "year"), dir)
  if (anyDuplicated(wb_long[c("iso3", "variable")])) fail("worldbank_lac.csv has duplicate values")
  wb <- wb_long |>
    dplyr::select(iso3, variable, value, year) |>
    tidyr::pivot_wider(names_from = variable, values_from = c(value, year),
                       names_glue = "{variable}{ifelse(.value == 'year', '_year', '')}")
  check_range(wb, c("internet_users_pct", "electricity_access_pct"), 0, 100)
  check_range(wb, "mobile_subs_per_100", 0, 400)
  check_range(wb, "nonlife_premium_pct_gdp", 0, 25)
  check_range(wb, "gov_effectiveness", -3.5, 3.5)
  check_range(wb, c("gdp_usd", "pop_total"), 1, Inf)

  countries |>
    dplyr::select(iso3, country, sub_region, sids, ccrif_member) |>
    dplyr::left_join(wb, by = "iso3") |>
    dplyr::left_join(dplyr::select(inform, -edition, -inform_natural, -hz_tsunami, -hz_epidemic),
                     by = "iso3") |>
    dplyr::left_join(dplyr::transmute(inform_update, iso3,
      vulnerability_update        = vulnerability,
      lack_coping_capacity_update = lack_coping_capacity,
      sendai_e1_update            = sendai_e1_score), by = "iso3") |>
    dplyr::left_join(dplyr::select(thinkhazard, iso3, thinkhazard_volcano = volcano), by = "iso3") |>
    dplyr::left_join(dplyr::select(volcano, iso3, n_volcanoes, max_vei), by = "iso3") |>
    dplyr::left_join(dplyr::transmute(inform_cc, iso3,
      cc_ha_baseline   = ha_baseline,
      cc_ha_rcp45_2050 = ha_rcp45_2050_const_pop,
      cc_ha_rcp85_2050 = ha_rcp85_2050_const_pop), by = "iso3") |>
    dplyr::left_join(dplyr::select(social, iso3, social_protection_pct,
                                   social_protection_year = year), by = "iso3") |>
    dplyr::left_join(gmw, by = "iso3") |>
    dplyr::arrange(match(iso3, LAC_ISO3))
}

if (sys.nframe() == 0L) {
  master <- build_master()
  gaps <- vapply(master, function(x) sum(is.na(x)), integer(1))
  for (col in names(gaps)[gaps > 0]) {
    message("  gap kept as NA: ", col, " (", gaps[[col]], "): ",
            paste(master$iso3[is.na(master[[col]])], collapse = ", "))
  }
  dir.create(here::here("data/processed"), showWarnings = FALSE)
  readr::write_csv(master, here::here("data/processed/lac_master.csv"), na = "")
  message("02_validate.R: wrote lac_master.csv, ", nrow(master), " countries, ", ncol(master), " columns.")
}
