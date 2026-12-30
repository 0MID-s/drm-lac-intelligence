library(testthat)
library(here)
here::i_am("drm-lac-intelligence.Rproj")
suppressMessages(source(here::here("R/03_score.R")))

master         <- readr::read_csv(here::here("data/processed/lac_master.csv"), show_col_types = FALSE, na = "")
inform_raw     <- readr::read_csv(here::here("data/raw/inform_lac.csv"), show_col_types = FALSE, na = "")
scores_int     <- readr::read_csv(here::here("data/processed/scores_intermediate.csv"), show_col_types = FALSE, na = "")
country_scores <- readr::read_csv(here::here("data/processed/country_scores.csv"), show_col_types = FALSE, na = "")
sens           <- readr::read_csv(here::here("data/processed/sensitivity.csv"), show_col_types = FALSE, na = "")
scored         <- score_all(master)
at <- function(df, iso, col) df[[col]][df$iso3 == iso]

# ---------------------------------------------------------------------------
# HAZ: the aggregation and the risk formula are those of INFORM
# ---------------------------------------------------------------------------
test_that("HAZ-01: inverted_geo_mean() reproduces INFORM's published natural hazard score for all 27 countries", {
  cols <- c("hz_earthquake", "hz_river_flood", "hz_tsunami", "hz_tropical_cyclone",
            "hz_coastal_flood", "hz_drought", "hz_epidemic")
  expect_equal(round(inverted_geo_mean(inform_raw, cols), 1), inform_raw$inform_natural)
})

test_that("HAZ-01: risk formula and class limits reproduce INFORM's published risk and class", {
  r <- risk_formula(inform_raw$inform_hazard_exposure, inform_raw$vulnerability, inform_raw$lack_coping_capacity)
  expect_equal(round(r, 1), inform_raw$inform_risk)
  expect_identical(as.character(risk_class(inform_raw$inform_risk)), inform_raw$inform_risk_class)
})

test_that("HAZ-02: five hazards, all scores between 0 and 10, no gaps", {
  expect_setequal(HAZARD_COLS, c("hz_tropical_cyclone", "hz_flood", "hz_earthquake", "hz_volcano", "hz_drought"))
  for (col in c(HAZARD_COLS, "hazard_exposure_score")) {
    expect_false(anyNA(scores_int[[col]]), info = col)
    expect_true(all(scores_int[[col]] >= 0 & scores_int[[col]] <= 10), info = col)
  }
})

test_that("HAZ-02: one high hazard raises the combined score more than a plain mean would", {
  one_high <- data.frame(a = 9, b = 1, c = 1)
  expect_gt(inverted_geo_mean(one_high, c("a", "b", "c")), mean(c(9, 1, 1)))
  expect_error(inverted_geo_mean(data.frame(a = 11), "a"), "between 0 and 10")
})

test_that("HAZ-03: volcanic class follows ThinkHazard!, then its published VEI rule, then none", {
  expect_identical(volcano_class(c("HIG", "no-data", "no-data", "no-data", "no-data"),
                                 c(9, 0, 1, 1, 1), c(2, NA, 4, 6, 1)),
                   c("HIG", "none", "MED", "HIG", "LOW"))
  expect_identical(at(scored, "VCT", "volcano_class"), "MED")  # La Soufriere, VEI 4
  expect_identical(at(scored, "BRB", "volcano_class"), "none")
  expect_identical(at(scored, "TTO", "volcano_class"), "none") # mud volcano only
})

# ---------------------------------------------------------------------------
# SCEN: scenarios
# ---------------------------------------------------------------------------
test_that("SCEN-01: scenarios exist for 2050 only; nothing is interpolated for 2030", {
  risk_cols <- grep("^risk_(baseline|rcp)", names(scores_int), value = TRUE)
  expect_setequal(risk_cols, c("risk_baseline", "risk_rcp45_2050", "risk_rcp85_2050"))
})

test_that("SCEN-02: the scenario change equals the published change in hazard and exposure", {
  he85 <- scored$risk_rcp85_2050^3 / (scored$vulnerability * scored$lack_coping_capacity)
  expect_equal(he85 - scored$hazard_exposure_score, scored$ha_change_rcp85_2050)
  he45 <- scored$risk_rcp45_2050^3 / (scored$vulnerability * scored$lack_coping_capacity)
  expect_equal(he45 - scored$hazard_exposure_score, scored$ha_change_rcp45_2050)
})

test_that("SCEN-02: taking out the constant conflict part inverts INFORM's own formula", {
  # natural 6 -> 7 with a constant human part of 3 must give back 6 -> 7
  ha <- function(natural) round(inverted_geo_mean(data.frame(n = natural, h = 3), c("n", "h")), 10)
  expect_equal(scenario_without_conflict(6, ha(6), ha(7)), 7)
  # the damped change is smaller than the change of the natural part alone
  expect_lt(ha(7) - ha(6), 1)
})

test_that("SCEN-03: a country without projections has no scenario value", {
  expect_identical(scores_int$iso3[is.na(scores_int$risk_rcp85_2050)], "ATG")
  expect_identical(scores_int$iso3[is.na(scores_int$risk_rcp45_2050)], "ATG")
})

# ---------------------------------------------------------------------------
# SENS: sensitivity
# ---------------------------------------------------------------------------
test_that("SENS-01: sensitivity_test() reports the committed values and is reproducible", {
  again <- round_scores(sensitivity_test(scored))
  expect_equal(as.data.frame(again), as.data.frame(sens))
  expect_true(all(sens$spearman > 0.90 & sens$spearman <= 1))
  expect_true(all(sens$first == "HTI"))
  expect_equal(sens$countries, ifelse(sens$kind == "scenario", 26, 27))
})

test_that("SENS-02: the table names the countries that are High or above in each test", {
  high <- stats::setNames(strsplit(sens$high_countries, " "), sens$test)
  he   <- rowMeans(scored[HAZARD_COLS])
  risk <- (he * scored$vulnerability * scored$lack_coping_capacity)^(1 / 3)
  expect_setequal(high[["Arithmetic mean of the five hazards"]], scored$iso3[round(risk, 1) >= 5.1])
  expect_setequal(high[["RCP8.5, 2050"]], scores_int$iso3[scores_int$risk_class_rcp85_2050 %in% c("High", "Very High")])
  expect_setequal(Reduce(intersect, high), c("HTI", "HND", "GTM", "NIC", "VEN"))
})

test_that("SENS-03: the largest change is measured against the baseline", {
  largest <- stats::setNames(sens$largest_change, sens$test)
  rise    <- function(col) max(scores_int[[col]] - scores_int$risk_baseline, na.rm = TRUE)
  expect_equal(largest[["RCP4.5, 2050"]], rise("risk_rcp45_2050"), tolerance = 1e-3)
  expect_equal(largest[["RCP8.5, 2050"]], rise("risk_rcp85_2050"), tolerance = 1e-3)
  expect_gt(largest[["RCP8.5, 2050, conflict part taken out"]], largest[["RCP8.5, 2050"]])
})

# ---------------------------------------------------------------------------
# EWS / NBS / REC
# ---------------------------------------------------------------------------
test_that("EWS-01: early-warning enablers are scored only where an E-1 score exists", {
  expect_identical(is.na(scores_int$ews_enablers_score), is.na(scores_int$sendai_e1_score))
  expect_equal(sum(!is.na(scores_int$ews_enablers_score)), 20)
  hti <- (10 * 0.5 + (47.9 + 65 + 53.9) / 30) / 2
  expect_equal(at(scored, "HTI", "ews_enablers_score"), hti, tolerance = 0.01)
})

test_that("NBS-01: countries without mapped mangroves get no score", {
  none <- scores_int$iso3[is.na(scores_int$nbs_mangrove_score)]
  expect_setequal(none, c("ARG", "BOL", "CHL"))
  expect_true(all(scores_int$nbs_tier[scores_int$iso3 %in% none] == "No mapped mangroves"))
})

test_that("NBS-02: a change inside the 95% intervals does not move the score", {
  bra <- scored[scored$iso3 == "BRA", ]
  expect_false(bra$mangrove_change_clear)
  expect_equal(bra$nbs_mangrove_score, 0.7 * 10 + 0.3 * 5)
  sur <- scored[scored$iso3 == "SUR", ]
  expect_true(sur$mangrove_change_clear)
  expect_lt(sur$nbs_mangrove_score, 0.7 * 10 * log10(sur$mangrove_ha_2025) / 6 + 0.3 * 5)
})

test_that("REC-01: recovery readiness is the mean of three different indicators, all 27 countries", {
  expect_equal(scored$recovery_readiness_score,
               rowMeans(scored[c("rec_insurance", "rec_social", "rec_institutions")]))
  expect_false(anyNA(scored$recovery_readiness_score))
  expect_equal(at(scored, "BRB", "rec_insurance"), 10)
  expect_equal(at(scored, "HTI", "rec_social"), 0.66)
})

test_that("REC-02: no protection gap, code year or dollar gap estimate is left in the outputs", {
  gone <- c("protection_gap", "structural_gap_usd", "structural_vuln_score", "code_year",
            "sendai_target_g", "insurance_penetration", "exposure_score")
  expect_false(any(gone %in% c(names(scores_int), names(country_scores))))
})

# ---------------------------------------------------------------------------
# FIN: link to financing instruments
# ---------------------------------------------------------------------------
test_that("FIN-01: contingent credit needs high risk and a reported strategy", {
  cc <- scored$iso3[scored$fin_contingent_credit]
  expect_true(all(scored$risk_class_baseline[scored$fin_contingent_credit] %in% c("High", "Very High")))
  expect_true(all(scored$sendai_e1_score[scored$fin_contingent_credit] > 0.5))
  expect_setequal(cc, c("GTM", "PER", "COL"))
  expect_false(any(scored$fin_contingent_credit & scored$fin_technical_assistance))
  expect_false("HND" %in% cc)  # high risk, but no E-1 score
  # Haiti is exactly at 0.5: "moderate", not "substantial", in the UN benchmark
  expect_equal(at(scored, "HTI", "sendai_e1_score"), 0.5)
  expect_true(at(scored, "HTI", "fin_technical_assistance"))
})

test_that("FIN-02: CCRIF membership comes from the member list, not from a score", {
  expect_equal(sum(scores_int$ccrif_member), 13)
  label <- scores_int$finance_options[scores_int$fin_parametric & scores_int$ccrif_member]
  expect_true(all(grepl("(CCRIF member)", label, fixed = TRUE)))
})

# ---------------------------------------------------------------------------
# OUT: outputs
# ---------------------------------------------------------------------------
test_that("OUT-01: the committed outputs are what the code produces from lac_master.csv", {
  tmp <- tempfile(fileext = ".csv")
  readr::write_csv(round_scores(scored), tmp, na = "")
  expect_identical(readLines(tmp), readLines(here::here("data/processed/scores_intermediate.csv")))
  expect_identical(readLines(tmp), readLines(here::here("dashboard/data/scores_intermediate.csv")))
})

test_that("OUT-02: country_scores.csv has the headline columns, 27 countries, ranks 1 to 27", {
  expect_identical(names(country_scores), COUNTRY_SCORE_COLS)
  expect_equal(country_scores$risk_rank, 1:27)
  expect_equal(country_scores$iso3[1], "HTI")
})
