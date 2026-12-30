# R/03_score.R — DRM scoring engine
# Run from repo root: Rscript R/03_score.R
# Input:  data/processed/lac_master.csv
# Output: data/processed/scores_intermediate.csv, country_scores.csv, sensitivity.csv
#         dashboard/data/scores_intermediate.csv (copy for the dashboard)
#
# Four indices, all on a 0-10 scale:
#   1. Multi-hazard risk            10 = highest risk
#   2. Early-warning enablers       10 = best (national strategy and communication reach only)
#   3. Recovery readiness           10 = best (insurance, social protection, government effectiveness)
#   4. Mangrove NbS feasibility     10 = best (extent and trend of existing mangroves)
suppressPackageStartupMessages(library(here))
source(here::here("shared/R/utils.R"))
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(readr))

# ============================================================
# CONSTANTS
# ============================================================

# The five hazards of the index, equal weights as in INFORM
HAZARD_COLS <- c("hz_tropical_cyclone", "hz_flood", "hz_earthquake", "hz_volcano", "hz_drought")
HAZARD_LABELS <- c(
  hz_tropical_cyclone = "Tropical cyclone", hz_flood = "Flood", hz_earthquake = "Earthquake",
  hz_volcano = "Volcano", hz_drought = "Drought"
)

# ThinkHazard! publishes volcanic hazard as three classes. They become numbers by
# cutting the 0-10 scale into three equal parts and taking the middle of each part.
# "none" = no volcano within 100 km in ThinkHazard! and none in the NOAA NCEI list.
VOLCANO_SCALE <- c(none = 0, LOW = 10 / 6, MED = 5, HIG = 50 / 6)

# Class limits of the INFORM Risk Index 2025, applied as in INFORM to the value
# rounded to one decimal
INFORM_CLASS_LIMITS <- c("Low" = 2.2, "Medium" = 3.2, "High" = 5.1, "Very High" = 6.9)
RISK_CLASSES <- c("Very Low", names(INFORM_CLASS_LIMITS))

SCENARIOS <- c("baseline", "rcp45_2050", "rcp85_2050")

# The UN metadata for the E-1 score (SDG indicator 1.5.3, section 4.c) calls the
# implementation of a national strategy "substantial" if the score is higher than 0.5
E1_SUBSTANTIAL <- 0.5

# ============================================================
# HELPERS
# ============================================================

risk_class <- function(x) {
  idx <- findInterval(round(x, 1) + 1e-9, INFORM_CLASS_LIMITS)
  factor(RISK_CLASSES[idx + 1], levels = RISK_CLASSES)
}

#' Low, Medium or High: three equal parts of the 0-10 scale
tier3 <- function(x) {
  factor(dplyr::case_when(is.na(x) ~ NA_character_, x < 10 / 3 ~ "Low",
                          x < 20 / 3 ~ "Medium", TRUE ~ "High"),
         levels = c("Low", "Medium", "High"))
}

risk_formula <- function(hazard_exposure, vulnerability, lack_coping_capacity) {
  (hazard_exposure * vulnerability * lack_coping_capacity)^(1 / 3)
}

# ============================================================
# MODULE 1: HAZARD AND EXPOSURE
# ============================================================

#' Volcanic hazard class per country
#'
#' ThinkHazard! has no volcanic level ("no-data") for some countries. Where NOAA NCEI
#' lists no volcano either, the class is "none". Where NOAA NCEI does list one, the
#' published ThinkHazard! rule is applied to the largest eruption on record:
#' VEI 5 or more = high, VEI 3-4 = medium, below 3 = low.
volcano_class <- function(thinkhazard_level, n_volcanoes, max_vei) {
  dplyr::case_when(
    thinkhazard_level %in% c("HIG", "MED", "LOW") ~ thinkhazard_level,
    n_volcanoes == 0 ~ "none",
    max_vei >= 5     ~ "HIG",
    max_vei >= 3     ~ "MED",
    max_vei >= 0     ~ "LOW",
    TRUE             ~ NA_character_
  )
}

#' Five hazard scores and their combination, as in the INFORM Risk Index
#'
#' Cyclone, earthquake and drought are INFORM scores. Flood joins the INFORM river and
#' coastal flood scores. All of them already contain the number and share of people exposed,
#' so population is not multiplied in again. INFORM has no volcanic score; see volcano_class().
score_hazard <- function(lac) {
  lac$hz_flood <- inverted_geo_mean(lac, c("hz_river_flood", "hz_coastal_flood"))
  lac$volcano_class <- volcano_class(lac$thinkhazard_volcano, lac$n_volcanoes, lac$max_vei)
  if (anyNA(lac$volcano_class)) {
    stop("score_hazard: no volcanic class for ", paste(lac$iso3[is.na(lac$volcano_class)], collapse = ", "))
  }
  lac$hz_volcano <- unname(VOLCANO_SCALE[lac$volcano_class])
  lac$hazard_exposure_score <- inverted_geo_mean(lac, HAZARD_COLS)
  # Volcanic classes are too coarse to be compared with the four INFORM-based scores
  scored <- setdiff(HAZARD_COLS, "hz_volcano")
  lac$highest_scored_hazard <- unname(HAZARD_LABELS[
    scored[max.col(as.matrix(lac[scored]), ties.method = "first")]])
  lac
}

# ============================================================
# MODULE 2: RISK, BASELINE AND SCENARIOS
# ============================================================

#' Multi-hazard risk = cube root of hazard-exposure x vulnerability x lack of coping capacity
#'
#' Scenarios add the change in the hazard and exposure score that INFORM Climate Change
#' publishes for 2050 with population held constant. Its climate-driven parts are river flood,
#' coastal flood, drought, malaria and dengue. Cyclone wind, earthquake and volcanic hazard,
#' vulnerability and coping capacity stay at their baseline values. The published score also
#' holds a conflict part that its authors keep constant. It dampens the change; see
#' scenario_without_conflict() and the scenario rows of sensitivity_test().
score_risk <- function(lac) {
  lac$ha_change_rcp45_2050 <- round(lac$cc_ha_rcp45_2050 - lac$cc_ha_baseline, 1)
  lac$ha_change_rcp85_2050 <- round(lac$cc_ha_rcp85_2050 - lac$cc_ha_baseline, 1)
  he <- list(
    baseline   = lac$hazard_exposure_score,
    rcp45_2050 = pmin(pmax(lac$hazard_exposure_score + lac$ha_change_rcp45_2050, 0), 10),
    rcp85_2050 = pmin(pmax(lac$hazard_exposure_score + lac$ha_change_rcp85_2050, 0), 10)
  )
  lac$hazard_exposure_rcp45_2050 <- he$rcp45_2050
  lac$hazard_exposure_rcp85_2050 <- he$rcp85_2050
  for (s in SCENARIOS) {
    lac[[paste0("risk_", s)]] <- risk_formula(he[[s]], lac$vulnerability, lac$lack_coping_capacity)
    lac[[paste0("risk_class_", s)]] <- risk_class(lac[[paste0("risk_", s)]])
  }
  lac$risk_rank <- rank(-lac$risk_baseline, ties.method = "min")
  lac
}

#' Hazard and exposure in a scenario with the constant conflict part taken out
#'
#' INFORM joins natural and human hazard as an equally weighted geometric mean of
#' g(x) = (10 - x) / 10 * 9 + 1. With the human part constant, the ratio of g for the natural
#' part alone is the square of the ratio for the published score.
scenario_without_conflict <- function(hazard_exposure, cc_baseline, cc_scenario) {
  g <- function(x) (10 - x) / 10 * 9 + 1
  pmin(pmax((10 - g(hazard_exposure) * (g(cc_scenario) / g(cc_baseline))^2) / 9 * 10, 0), 10)
}

#' How far does the ranking depend on choices made in this project?
#'
#' 1. Hazard weights drawn at random within +/- `spread` of equal weights.
#' 2. Named alternatives for the choices that are not taken from INFORM.
#' 3. The vulnerability and coping capacity that INFORM updated in December 2026. It published
#'    no hazard scores with them, so the 2025 edition stays the baseline.
#' 4. The two scenarios, as scored and with the conflict part taken out, for the countries
#'    that have a projection.
#' Every row is compared with the baseline. `largest_change` is the largest change of a risk
#' score in points, up or down. `high_countries` lists the countries in the class
#' High or Very High; for the random weights, those that are in it in every draw.
sensitivity_test <- function(lac, n_draws = 1000, spread = 0.20, seed = 42) {
  base <- lac$risk_baseline
  top5 <- lac$iso3[order(-base)][1:5]
  compare <- function(he, label, kind, vulnerability = lac$vulnerability, coping = lac$lack_coping_capacity) {
    r  <- risk_formula(he, vulnerability, coping)
    ok <- !is.na(r)
    dplyr::tibble(
      kind = kind, test = label, countries = sum(ok),
      spearman = stats::cor(base[ok], r[ok], method = "spearman"),
      top5_kept = sum(lac$iso3[order(-r)][1:5] %in% top5),
      first = lac$iso3[which.max(r)],
      class_changes = sum(risk_class(r[ok]) != risk_class(base[ok])),
      largest_change = max(abs(r[ok] - base[ok])),
      high_countries = paste(lac$iso3[risk_class(r) %in% c("High", "Very High")], collapse = " "))
  }
  set.seed(seed)
  draws <- dplyr::bind_rows(lapply(seq_len(n_draws), function(i) {
    w <- stats::setNames(stats::runif(length(HAZARD_COLS), 1 - spread, 1 + spread), HAZARD_COLS)
    compare(inverted_geo_mean(lac, HAZARD_COLS, w), paste("draw", i), "weights")
  }))

  no_volcano <- setdiff(HAZARD_COLS, "hz_volcano")
  alt_volc   <- dplyr::mutate(lac, hz_volcano = unname(c(none = 0, LOW = 10 / 3, MED = 20 / 3, HIG = 10)[volcano_class]))
  alt_flood  <- dplyr::mutate(lac, hz_flood = pmax(hz_river_flood, hz_coastal_flood))
  alternatives <- dplyr::bind_rows(
    compare(inverted_geo_mean(lac, no_volcano), "Volcanic hazard left out", "alternative"),
    compare(inverted_geo_mean(alt_volc, HAZARD_COLS), "Volcanic classes scored 3.3, 6.7 and 10", "alternative"),
    compare(inverted_geo_mean(alt_flood, HAZARD_COLS), "Flood = higher of river and coastal flood", "alternative"),
    compare(rowMeans(lac[HAZARD_COLS]), "Arithmetic mean of the five hazards", "alternative")
  )
  he0 <- lac$hazard_exposure_score
  edition <- compare(he0, "Vulnerability and coping capacity as of December 2026", "edition",
                     lac$vulnerability_update, lac$lack_coping_capacity_update)
  scenarios <- dplyr::bind_rows(
    compare(he0 + lac$ha_change_rcp45_2050, "RCP4.5, 2050", "scenario"),
    compare(he0 + lac$ha_change_rcp85_2050, "RCP8.5, 2050", "scenario"),
    compare(scenario_without_conflict(he0, lac$cc_ha_baseline, lac$cc_ha_rcp45_2050),
            "RCP4.5, 2050, conflict part taken out", "scenario"),
    compare(scenario_without_conflict(he0, lac$cc_ha_baseline, lac$cc_ha_rcp85_2050),
            "RCP8.5, 2050, conflict part taken out", "scenario")
  )
  dplyr::bind_rows(
    dplyr::summarise(draws, kind = "weights",
      test = sprintf("Hazard weights +/- %.0f%%, %d draws (worst case)", 100 * spread, n_draws),
      countries = min(countries), spearman = min(spearman), top5_kept = min(top5_kept),
      first = paste(unique(first), collapse = ", "), class_changes = max(class_changes),
      largest_change = max(largest_change),
      high_countries = paste(Reduce(intersect, strsplit(high_countries, " ")), collapse = " ")),
    alternatives,
    edition,
    scenarios
  )
}

# ============================================================
# MODULE 3: EARLY-WARNING ENABLERS
# ============================================================

#' Two enabling conditions for early warning, each 0-10 and weighted equally
#'
#' Strategy: Sendai Framework Monitor score E-1 (adoption and implementation of a national
#' disaster risk reduction strategy) as held in INFORM 2025.
#' Reach: mean of internet users, mobile subscriptions (capped at 100 per 100 people) and
#' access to electricity.
#' Not measured: hazard monitoring, forecasting and response capacity. A country without an
#' E-1 score gets no index value.
score_ews <- function(lac) {
  lac$ews_strategy <- 10 * lac$sendai_e1_score
  lac$ews_reach <- (lac$internet_users_pct + pmin(lac$mobile_subs_per_100, 100) +
                      lac$electricity_access_pct) / 3 / 10
  lac$ews_enablers_score <- (lac$ews_strategy + lac$ews_reach) / 2
  lac$ews_tier <- tier3(lac$ews_enablers_score)
  lac
}

# ============================================================
# MODULE 4: MANGROVE NbS FEASIBILITY
# ============================================================

#' Feasibility of mangrove-based protection: 70% extent, 30% trend
#'
#' Extent: log10 of the mapped area in 2025; 1 ha = 0, 1,000,000 ha = 10.
#' Trend: net change 2010-2025; -50% = 0, no change = 5, +50% = 10. A change counts only
#' if the published 95% intervals of the two years do not overlap; otherwise it is treated as
#' zero. The interval is the same percentage of the area in every country (-6.7% to +9.6%), so
#' in practice net changes between about -15% and +17% are ignored.
#' Countries without mapped mangroves get no score.
score_nbs <- function(lac) {
  change <- lac$mangrove_ha_2025 / lac$mangrove_ha_2010 - 1
  clear <- lac$mangrove_lo95_2025 > lac$mangrove_hi95_2010 |
    lac$mangrove_hi95_2025 < lac$mangrove_lo95_2010
  lac$mangrove_change_pct <- 100 * change
  lac$mangrove_change_clear <- clear
  extent <- pmin(pmax(10 * log10(lac$mangrove_ha_2025) / 6, 0), 10)
  trend  <- 10 * (pmin(pmax(ifelse(clear, change, 0), -0.5), 0.5) + 0.5)
  lac$nbs_mangrove_score <- 0.70 * extent + 0.30 * trend
  lac$nbs_tier <- factor(ifelse(lac$mangroves_mapped, as.character(tier3(lac$nbs_mangrove_score)),
                                "No mapped mangroves"),
                         levels = c("No mapped mangroves", "Low", "Medium", "High"))
  lac
}

# ============================================================
# MODULE 5: RECOVERY READINESS
# ============================================================

#' Mean of three components, each used once
#'
#' Insurance: non-life premiums as a share of GDP, relative to the highest value in the group.
#' Social protection: share of people covered by at least one benefit.
#' Institutions: World Bank government effectiveness, -2.5 to +2.5 moved to 0-10.
score_recovery <- function(lac) {
  lac$rec_insurance <- 10 * lac$nonlife_premium_pct_gdp / max(lac$nonlife_premium_pct_gdp)
  lac$rec_social    <- lac$social_protection_pct / 10
  lac$rec_institutions <- pmin(pmax(2 * (lac$gov_effectiveness + 2.5), 0), 10)
  lac$recovery_readiness_score <- (lac$rec_insurance + lac$rec_social + lac$rec_institutions) / 3
  lac$recovery_tier <- tier3(lac$recovery_readiness_score)
  lac
}

# ============================================================
# MODULE 6: LINK TO FINANCING INSTRUMENTS
# ============================================================

#' Screening rules that point to an instrument worth examining; not an eligibility test
#'
#' Technical assistance: no E-1 score, or implementation below "substantial" (E-1 of 0.5 or less).
#' Contingent credit: risk class High or Very High and E-1 above 0.5. The World Bank
#' asks for a satisfactory disaster risk management programme before it approves a Cat DDO.
#' Parametric insurance: cyclone or earthquake score of 5 or more, two perils that CCRIF SPC
#' insures. Membership of CCRIF SPC is shown separately.
link_finance <- function(lac) {
  strategy_ok <- !is.na(lac$sendai_e1_score) & lac$sendai_e1_score > E1_SUBSTANTIAL
  lac$fin_technical_assistance <- !strategy_ok
  lac$fin_contingent_credit <- lac$risk_class_baseline %in% c("High", "Very High") & strategy_ok
  lac$fin_parametric <- pmax(lac$hz_tropical_cyclone, lac$hz_earthquake) >= 5
  parametric_label <- ifelse(lac$ccrif_member, "parametric insurance (CCRIF member)",
                             "parametric insurance (not a CCRIF member)")
  lac$finance_options <- mapply(function(ta, cc, pi, label) {
    opts <- c(if (ta) "technical assistance", if (cc) "contingent credit", if (pi) label)
    if (length(opts) == 0) "none flagged" else paste(opts, collapse = "; ")
  }, lac$fin_technical_assistance, lac$fin_contingent_credit, lac$fin_parametric, parametric_label,
  USE.NAMES = FALSE)
  lac
}

# ============================================================
# OUTPUT ASSEMBLY
# ============================================================

COUNTRY_SCORE_COLS <- c(
  "iso3", "country", "sub_region", "sids", "risk_rank",
  "hazard_exposure_score", "vulnerability", "lack_coping_capacity",
  "risk_baseline", "risk_rcp45_2050", "risk_rcp85_2050",
  "risk_class_baseline", "risk_class_rcp45_2050", "risk_class_rcp85_2050",
  "ews_enablers_score", "recovery_readiness_score", "nbs_mangrove_score",
  "ccrif_member", "finance_options"
)

score_all <- function(lac) {
  lac |> score_hazard() |> score_risk() |> score_ews() |> score_nbs() |> score_recovery() |> link_finance()
}

round_scores <- function(df) dplyr::mutate(df, dplyr::across(dplyr::where(is.double), ~ round(.x, 4)))

if (sys.nframe() == 0L) {
  master <- readr::read_csv(here::here("data/processed/lac_master.csv"), show_col_types = FALSE, na = "")
  scores <- score_all(master)
  sens   <- sensitivity_test(scores)

  out <- round_scores(scores)
  readr::write_csv(out, here::here("data/processed/scores_intermediate.csv"), na = "")
  readr::write_csv(out, here::here("dashboard/data/scores_intermediate.csv"), na = "")
  readr::write_csv(dplyr::arrange(out[COUNTRY_SCORE_COLS], risk_rank),
                   here::here("data/processed/country_scores.csv"), na = "")
  readr::write_csv(round_scores(sens), here::here("data/processed/sensitivity.csv"), na = "")
  message("03_score.R: scored ", nrow(out), " countries. Highest risk: ",
          paste(out$country[order(-out$risk_baseline)][1:5], collapse = ", "))
}
