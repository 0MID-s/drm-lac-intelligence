# R/01_fetch.R — Data ingestion pipeline
# Run from repo root:
#   Rscript R/01_fetch.R             checks that the committed raw files are present and complete
#   Rscript R/01_fetch.R --refresh   downloads every source again and rewrites data/raw/*.csv
#
# Every value comes from a published dataset. There is no fallback: if a source cannot be
# downloaded, if a fixed edition has changed, or if a country is missing where the source
# should cover it, the script stops. Gaps in a source stay NA.
#
# Sources: INFORM Risk Index, INFORM Climate Change, ThinkHazard!, NOAA NCEI volcano databases,
# Global Mangrove Watch, World Bank (WDI, WGI, GFDD), ILO, UN M49, CCRIF SPC.
# Edition, address, licence, retrieval date and checksum of each: data/raw/SOURCES.csv
#
# --refresh needs the package readxl in addition to the packages in renv.lock.
library(here)
here::i_am("drm-lac-intelligence.Rproj")

# Canonical country list — DO NOT modify; downstream join key
LAC_ISO3 <- c(
  "ARG","BOL","BRA","CHL","COL","ECU","GUY","PER","SUR","VEN",
  "BLZ","CRI","GTM","HND","MEX","NIC","PAN","SLV",
  "ATG","BRB","DOM","GRD","HTI","JAM","LCA","TTO","VCT"
)

COUNTRY_NAMES <- c(
  ARG = "Argentina",      BOL = "Bolivia",          BRA = "Brazil",
  CHL = "Chile",          COL = "Colombia",         ECU = "Ecuador",
  GUY = "Guyana",         PER = "Peru",             SUR = "Suriname",
  VEN = "Venezuela",      BLZ = "Belize",           CRI = "Costa Rica",
  GTM = "Guatemala",      HND = "Honduras",         MEX = "Mexico",
  NIC = "Nicaragua",      PAN = "Panama",           SLV = "El Salvador",
  ATG = "Antigua and Barbuda", BRB = "Barbados",    DOM = "Dominican Republic",
  GRD = "Grenada",        HTI = "Haiti",            JAM = "Jamaica",
  LCA = "Saint Lucia",    TTO = "Trinidad and Tobago",
  VCT = "Saint Vincent and the Grenadines"
)

RAW_FILES <- c(
  "countries_lac.csv", "inform_lac.csv", "inform_update_lac.csv", "inform_cc_lac.csv",
  "thinkhazard_lac.csv", "volcano_lac.csv", "gmw_lac.csv", "worldbank_lac.csv",
  "social_protection_lac.csv"
)

# ── Source register ───────────────────────────────────────────────────────────
# sha256 is given for fixed editions only. APIs and web pages change, so their
# checksum is recorded at download but not enforced.

SOURCE_REGISTER <- tibble::tribble(
  ~id, ~publisher, ~title, ~edition, ~url, ~licence, ~licence_url, ~sha256_fixed,
  "inform", "INFORM / European Commission Joint Research Centre",
  "INFORM Risk Index 2025", "2nd edition, v0.7.0, 31 March 2025",
  "https://data.humdata.org/dataset/f5ec2ee7-8a1b-49b4-864b-70bdb582a022/resource/11a789fc-e9b3-48c6-b1e6-260959799220/download/inform_risk_2025_v070.xlsx",
  "CC BY 4.0", "https://data.humdata.org/dataset/inform-risk-index",
  "df5c7dec0a94876629509a3a369107dbe2f9a5f6567f803af9e2a05c88b02749",

  "inform_trend", "INFORM / European Commission Joint Research Centre",
  "INFORM Risk Index, trend data (inform_risk_index_trends.csv)",
  "File updated 7 December 2026, values for 2025",
  "https://data.humdata.org/dataset/f5ec2ee7-8a1b-49b4-864b-70bdb582a022/resource/b1d4a203-ef6e-44f7-9895-17c127aeaaee/download/inform_risk_index_trends.csv",
  "CC BY", "https://data.humdata.org/dataset/inform-risk-index", NA,

  "inform_indicators", "INFORM / European Commission Joint Research Centre",
  "INFORM Risk Index, indicator values (inform_risk_index.csv)",
  "File updated 7 December 2026",
  "https://data.humdata.org/dataset/f5ec2ee7-8a1b-49b4-864b-70bdb582a022/resource/7467184f-ac86-4b4a-895c-27c8ad7179ee/download/inform_risk_index.csv",
  "CC BY", "https://data.humdata.org/dataset/inform-risk-index", NA,

  "inform_cc", "European Commission Joint Research Centre (S. Marzi)",
  "Projected Effects of Climate Change on Humanitarian Crisis within INFORM framework",
  "Zenodo record 14537485, 20 December 2024, doi:10.5281/zenodo.14537485",
  "https://zenodo.org/api/records/14537485/files/INFORM%20Climate%20Change%20Data.xlsx/content",
  "CC BY 4.0", "https://zenodo.org/records/14537485",
  "ca5030605134b4fab9e15b16ba8d0084249b2fa5a5d57258c9d6c9192c6d76b5",

  "thinkhazard", "Global Facility for Disaster Reduction and Recovery (GFDRR)",
  "ThinkHazard! country reports", "Version 2, data published 30 June 2020",
  "https://thinkhazard.org/en/report/{code}.json",
  "CC BY (classified hazard levels)", "https://thinkhazard.org/en/about", NA,

  "volcano", "NOAA National Centers for Environmental Information",
  "NCEI/WDS Global Significant Volcanic Eruptions Database and Volcano Locations Database",
  "doi:10.7289/V5JW8BSH, as served on the retrieval date",
  "https://www.ngdc.noaa.gov/hazel/hazard-service/api/v1/volcanolocs?page={page}",
  "US federal government data, unrestricted access",
  "https://www.ncei.noaa.gov/access/metadata/landing-page/bin/iso?id=gov.noaa.ngdc.mgg.hazards:G10147", NA,

  "gmw", "Global Mangrove Watch, Aberystwyth University",
  "Global Mangrove Watch annual time series, country statistics (area corrected)",
  "v4.1.12, July 2026, Zenodo record 21346457",
  "https://zenodo.org/api/records/21346457/files/gmw_v4_timeseries_4112_gmw_country_stats_corr_area_formatted.xlsx/content",
  "CC BY 4.0", "https://zenodo.org/records/21346457",
  "b658e27301dd70be1839efeeb84217d989dd16d297d51a2fd5a47e3a20e09fc6",

  "worldbank", "World Bank",
  "World Development Indicators, Worldwide Governance Indicators, Global Financial Development Database",
  "API, latest value per country and indicator (year given per value)",
  "https://api.worldbank.org/v2/country/{iso3}/indicator/{indicator}",
  "CC BY 4.0", "https://datacatalog.worldbank.org/public-licenses", NA,

  "ilo", "International Labour Organization",
  "ILOSTAT, SDG indicator 1.3.1: population covered by at least one social protection benefit",
  "Series SDG_0131_SEX_SOC_RT_A, latest year per country",
  "https://rplumber.ilo.org/data/indicator/?id=SDG_0131_SEX_SOC_RT_A&format=.csv",
  "CC BY 4.0", "https://www.ilo.org/rights-and-permissions", NA,

  "m49", "United Nations Statistics Division",
  "Standard country or area codes for statistical use (M49)", "As served on the retrieval date",
  "https://unstats.un.org/unsd/methodology/m49/overview/",
  "Classification only (region and SIDS membership)", "https://unstats.un.org/unsd/methodology/m49/", NA,

  "ccrif", "CCRIF SPC", "About us: list of members", "As served on the retrieval date",
  "https://www.ccrif.org/about-us",
  "Membership only", "https://www.ccrif.org/about-us", NA
)

# ── Download helpers ──────────────────────────────────────────────────────────

#' Download one file; stop on any failure or on an unexpected checksum
download_source <- function(url, dest, sha256 = NA) {
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  old <- options(timeout = 300, HTTPUserAgent = "Mozilla/5.0 (compatible; research-script/1.0)")
  on.exit(options(old))
  status <- tryCatch(
    utils::download.file(url, dest, mode = "wb", quiet = TRUE, method = "libcurl"),
    error = function(e) stop("Download failed: ", url, "\n", conditionMessage(e), call. = FALSE)
  )
  if (status != 0 || !file.exists(dest) || file.size(dest) == 0) {
    stop("Download failed: ", url, call. = FALSE)
  }
  if (!is.na(sha256)) {
    got <- digest::digest(file = dest, algo = "sha256")
    if (!identical(got, sha256)) {
      stop("The file at ", url, " is not the edition this project uses.\n",
           "Expected sha256 ", sha256, "\nReceived sha256 ", got, call. = FALSE)
    }
  }
  invisible(dest)
}

#' Stop unless all 27 countries are present exactly once
require_all_countries <- function(iso3, label) {
  missing <- setdiff(LAC_ISO3, iso3)
  if (length(missing) > 0) stop(label, ": missing ", paste(missing, collapse = ", "), call. = FALSE)
  if (anyDuplicated(iso3)) stop(label, ": duplicated country rows", call. = FALSE)
  invisible(TRUE)
}

register_row <- function(id) SOURCE_REGISTER[SOURCE_REGISTER$id == id, ]

#' Published text to number; the sources' own markers for "no data" become NA
to_number <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", "x", "No data", "..", "NA")] <- NA
  out <- suppressWarnings(as.numeric(x))
  if (any(is.na(out) & !is.na(x))) {
    stop("Unexpected text in a numeric column: ",
         paste(unique(x[is.na(out) & !is.na(x)]), collapse = ", "), call. = FALSE)
  }
  out
}

# ── Section 1: Countries, UN region, SIDS list, CCRIF membership ──────────────

# Name used by ccrif.org for each member government in this study
CCRIF_NAMES <- c(
  "Antigua and Barbuda" = "ATG", "Barbados" = "BRB", "Belize" = "BLZ", "Grenada" = "GRD",
  "Guatemala" = "GTM", "Haiti" = "HTI", "Honduras" = "HND", "Jamaica" = "JAM",
  "Nicaragua" = "NIC", "Panama" = "PAN", "St. Lucia" = "LCA",
  "St. Vincent and the Grenadines" = "VCT", "Trinidad and Tobago" = "TTO"
)
CCRIF_OUTSIDE_STUDY <- c(
  "Anguilla", "The Bahamas", "Bermuda", "British Virgin Islands", "Cayman Islands", "Dominica",
  "Montserrat", "St. Kitts and Nevis", "Sint Maarten", "Turks and Caicos Islands"
)

#' ISO codes of the member governments listed on the page "About us" of ccrif.org
#'
#' The page "Member countries" is not used. On 31 December 2026 it left out Honduras, which
#' "About us" lists and which received a payout in 2024, and still linked El Salvador.
read_ccrif_members <- function(file) {
  items   <- trimws(xml2::xml_text(xml2::xml_find_all(xml2::read_html(file), "//li")))
  groups  <- grep("^[0-9]+ (Caribbean|Central American) governments:", items, value = TRUE)
  members <- trimws(unlist(strsplit(sub("^[^:]*:", "", groups), ",")))
  unknown <- setdiff(members, c(names(CCRIF_NAMES), CCRIF_OUTSIDE_STUDY))
  if (length(groups) != 2 || length(unknown) > 0) {
    stop("CCRIF member list has changed; unknown entries: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  unname(CCRIF_NAMES[intersect(members, names(CCRIF_NAMES))])
}

fetch_countries <- function(src_dir) {
  m49_file <- download_source(register_row("m49")$url, file.path(src_dir, "m49.html"))
  rows  <- xml2::xml_find_all(xml2::read_html(m49_file), "//tr[td]")
  cells <- lapply(rows, function(r) trimws(xml2::xml_text(xml2::xml_find_all(r, "./td"))))
  # Columns: 8 region within Latin America and the Caribbean, 10 M49 code, 12 ISO3, 15 SIDS
  cells <- cells[vapply(cells, function(x) length(x) >= 15 && x[12] %in% LAC_ISO3, logical(1))]
  m49 <- tibble::tibble(
    iso3       = vapply(cells, `[`, character(1), 12),
    m49_code   = vapply(cells, `[`, character(1), 10),
    sub_region = vapply(cells, `[`, character(1), 8),
    sids       = vapply(cells, `[`, character(1), 15) == "x"
  ) |> dplyr::distinct(iso3, .keep_all = TRUE)
  require_all_countries(m49$iso3, "UN M49")

  ccrif_file <- download_source(register_row("ccrif")$url, file.path(src_dir, "ccrif_members.html"))

  tibble::tibble(iso3 = LAC_ISO3, country = unname(COUNTRY_NAMES[LAC_ISO3])) |>
    dplyr::left_join(m49, by = "iso3") |>
    dplyr::mutate(ccrif_member = iso3 %in% read_ccrif_members(ccrif_file))
}

# ── Section 2: INFORM Risk Index ──────────────────────────────────────────────

fetch_inform <- function(src_dir) {
  reg  <- register_row("inform")
  file <- download_source(reg$url, file.path(src_dir, "inform_risk_2025_v070.xlsx"), reg$sha256_fixed)

  idx <- suppressMessages(readxl::read_excel(
    file, sheet = "INFORM Risk 2025 (a-z)", skip = 1, col_types = "text")) |>
    dplyr::filter(ISO3 %in% LAC_ISO3)
  raw <- suppressMessages(readxl::read_excel(
    file, sheet = "Indicator Data", skip = 1, col_types = "text"))
  names(raw)[2] <- "ISO3"
  raw <- dplyr::filter(raw, ISO3 %in% LAC_ISO3)

  out <- tibble::tibble(
    iso3                 = idx$ISO3,
    inform_risk            = to_number(idx[["INFORM RISK"]]),
    inform_risk_class      = idx[["RISK CLASS"]],
    inform_hazard_exposure = to_number(idx[["HAZARD & EXPOSURE"]]),
    inform_natural         = to_number(idx[["Natural"]]),
    hz_earthquake          = to_number(idx[["Earthquake"]]),
    hz_river_flood         = to_number(idx[["River Flood"]]),
    hz_coastal_flood       = to_number(idx[["Coastal flood"]]),
    hz_tropical_cyclone    = to_number(idx[["Tropical Cyclone"]]),
    hz_drought             = to_number(idx[["Drought"]]),
    hz_tsunami             = to_number(idx[["Tsunami"]]),
    hz_epidemic            = to_number(idx[["Epidemic"]]),
    vulnerability          = to_number(idx[["VULNERABILITY"]]),
    lack_coping_capacity   = to_number(idx[["LACK OF COPING CAPACITY"]])
  ) |>
    dplyr::left_join(
      tibble::tibble(iso3 = raw$ISO3, sendai_e1_score = round(to_number(raw[["SFM Indicator E-1 Score"]]), 4)),
      by = "iso3") |>
    dplyr::mutate(edition = "INFORM Risk Index 2025 v0.7.0")
  require_all_countries(out$iso3, "INFORM Risk Index")
  dplyr::arrange(out, match(iso3, LAC_ISO3))
}

# ── Section 3: INFORM Climate Change ──────────────────────────────────────────

fetch_inform_cc <- function(src_dir) {
  reg  <- register_row("inform_cc")
  file <- download_source(reg$url, file.path(src_dir, "inform_climate_change_data.xlsx"), reg$sha256_fixed)
  d <- readxl::read_excel(file, sheet = "Data") |> dplyr::filter(ISO3 %in% LAC_ISO3)
  # The dataset covers 182 countries; a country it leaves out keeps NA
  tibble::tibble(iso3 = LAC_ISO3) |>
    dplyr::left_join(
      dplyr::transmute(d,
        iso3 = ISO3,
        ha_baseline              = to_number(HA_baseline),
        ha_rcp45_2050_const_pop  = to_number(HA_RCP45_ConstantPop),
        ha_rcp85_2050_const_pop  = to_number(HA_RCP85_ConstantPop)),
      by = "iso3")
}

# ── Section 4: ThinkHazard! ───────────────────────────────────────────────────

# Country codes from the table that the ThinkHazard! method page links to (ADM0_TH.csv)
THINKHAZARD_CODES_URL <-
  "https://raw.githubusercontent.com/GFDRR/thinkhazardmethods/master/source/download/ADM0_TH.csv"
THINKHAZARD_LEVELS <- c("HIG", "MED", "LOW", "VLO", "no-data")

fetch_thinkhazard <- function(src_dir) {
  code_file <- download_source(THINKHAZARD_CODES_URL, file.path(src_dir, "thinkhazard", "ADM0_TH.csv"))
  codes <- utils::read.csv2(code_file, fileEncoding = "UTF-8-BOM", colClasses = "character")
  codes <- codes[codes$ISO3166_a3 %in% LAC_ISO3, ]
  require_all_countries(codes$ISO3166_a3, "ThinkHazard! code table")

  purrr::map_dfr(LAC_ISO3, function(iso) {
    code <- codes$ADM0_CODE[codes$ISO3166_a3 == iso]
    file <- download_source(sub("{code}", code, register_row("thinkhazard")$url, fixed = TRUE),
                            file.path(src_dir, "thinkhazard", paste0(iso, ".json")))
    rep  <- jsonlite::fromJSON(file)
    lev  <- stats::setNames(rep$hazardlevel$mnemonic, rep$hazardtype$mnemonic)
    if (!all(lev %in% THINKHAZARD_LEVELS) || !"VA" %in% names(lev)) {
      stop("ThinkHazard!: unexpected answer for ", iso, call. = FALSE)
    }
    tibble::tibble(iso3 = iso, adm0_code = code,
                   river_flood = lev[["FL"]], coastal_flood = lev[["CF"]], earthquake = lev[["EQ"]],
                   cyclone = lev[["CY"]], volcano = lev[["VA"]], water_scarcity = lev[["DG"]])
  })
}

# ── Section 5: NOAA NCEI volcano records ──────────────────────────────────────

# Spelling used by NOAA NCEI for the study countries that have at least one entry
NOAA_NAMES <- c(
  "Argentina" = "ARG", "Bolivia" = "BOL", "Chile" = "CHL", "Colombia" = "COL",
  "Costa Rica" = "CRI", "Ecuador" = "ECU", "El Salvador" = "SLV", "Grenada" = "GRD",
  "Guatemala" = "GTM", "Honduras" = "HND", "Mexico" = "MEX", "Nicaragua" = "NIC",
  "Panama" = "PAN", "Peru" = "PER", "St. Lucia" = "LCA",
  "St. Vincent & the Grenadines" = "VCT", "Trinidad" = "TTO"
)

fetch_noaa_pages <- function(service, src_dir) {
  base  <- sub("volcanolocs", service, register_row("volcano")$url, fixed = TRUE)
  read1 <- function(p) {
    file <- download_source(sub("{page}", p, base, fixed = TRUE),
                            file.path(src_dir, "noaa", paste0(service, "_", p, ".json")))
    jsonlite::fromJSON(file)
  }
  first <- read1(1)
  pages <- c(list(first), lapply(seq_len(first$totalPages)[-1], read1))
  out <- dplyr::bind_rows(lapply(pages, `[[`, "items"))
  if (nrow(out) != first$totalItems) stop("NOAA ", service, ": incomplete download", call. = FALSE)
  out
}

fetch_volcano <- function(src_dir) {
  locs   <- fetch_noaa_pages("volcanolocs", src_dir)
  events <- fetch_noaa_pages("volcanoes", src_dir)
  unknown <- setdiff(names(NOAA_NAMES), locs$country)
  if (length(unknown) > 0) stop("NOAA country spelling changed: ", paste(unknown, collapse = ", "), call. = FALSE)

  locs   <- dplyr::filter(locs, country %in% names(NOAA_NAMES)) |>
    dplyr::mutate(iso3 = NOAA_NAMES[country], mud = grepl("mud", morphology, ignore.case = TRUE))
  mud_id <- locs$id[locs$mud]
  events <- dplyr::filter(events, country %in% names(NOAA_NAMES), !volcanoLocationId %in% mud_id) |>
    dplyr::mutate(iso3 = NOAA_NAMES[country])

  n_volc <- dplyr::summarise(dplyr::group_by(locs, iso3),
                             n_volcanoes = sum(!mud), n_mud_volcanoes = sum(mud))
  n_evt  <- dplyr::summarise(dplyr::group_by(events, iso3),
                             n_significant_eruptions = dplyr::n(),
                             max_vei = if (all(is.na(vei))) NA_integer_ else max(vei, na.rm = TRUE),
                             last_significant_eruption = max(year))
  tibble::tibble(iso3 = LAC_ISO3) |>
    dplyr::left_join(n_volc, by = "iso3") |>
    dplyr::left_join(n_evt, by = "iso3") |>
    dplyr::mutate(dplyr::across(c(n_volcanoes, n_mud_volcanoes, n_significant_eruptions),
                                ~ dplyr::coalesce(.x, 0L)))
}

# ── Section 6: Global Mangrove Watch ──────────────────────────────────────────

fetch_gmw <- function(src_dir) {
  reg  <- register_row("gmw")
  file <- download_source(reg$url, file.path(src_dir, "gmw_v4112_country_stats.xlsx"), reg$sha256_fixed)
  get  <- function(sheet, prefix, years) {
    readxl::read_excel(file, sheet = sheet) |>
      dplyr::filter(iso %in% LAC_ISO3) |>
      dplyr::select(iso3 = iso, dplyr::all_of(as.character(years))) |>
      dplyr::mutate(dplyr::across(-iso3, to_number)) |>
      dplyr::rename_with(~ paste0(prefix, .x), -iso3)
  }
  d <- get("Extent", "mangrove_ha_", c(1996, 2010, 2020, 2025)) |>
    dplyr::left_join(get("lower95th", "mangrove_lo95_", c(2010, 2025)), by = "iso3") |>
    dplyr::left_join(get("upper95th", "mangrove_hi95_", c(2010, 2025)), by = "iso3")
  # A country without a row in the dataset has no mapped mangroves in any year
  tibble::tibble(iso3 = LAC_ISO3) |>
    dplyr::left_join(d, by = "iso3") |>
    dplyr::mutate(mangroves_mapped = iso3 %in% d$iso3,
                  dplyr::across(dplyr::where(is.numeric), ~ round(.x, 1)))
}

# ── Section 7: World Bank ─────────────────────────────────────────────────────

WORLD_BANK_INDICATORS <- tibble::tribble(
  ~variable,                 ~code,               ~db,
  "gdp_usd",                 "NY.GDP.MKTP.CD",     2L,
  "pop_total",               "SP.POP.TOTL",        2L,
  "internet_users_pct",      "IT.NET.USER.ZS",     2L,
  "mobile_subs_per_100",     "IT.CEL.SETS.P2",     2L,
  "electricity_access_pct",  "EG.ELC.ACCS.ZS",     2L,
  "gov_effectiveness",       "GOV_WGI_GE.EST",     3L,
  "nonlife_premium_pct_gdp", "GFDD.DI.10",        32L
)

fetch_worldbank <- function(src_dir) {
  purrr::pmap_dfr(WORLD_BANK_INDICATORS, function(variable, code, db) {
    url <- paste0("https://api.worldbank.org/v2/country/", paste(LAC_ISO3, collapse = ";"),
                  "/indicator/", code, "?format=json&per_page=5000&date=2010:2026&source=", db)
    file <- download_source(url, file.path(src_dir, "worldbank", paste0(code, ".json")))
    ans  <- jsonlite::fromJSON(file)
    if (length(ans) < 2 || is.null(ans[[2]]) || ans[[1]]$pages != 1) {
      stop("World Bank: no usable answer for ", code, call. = FALSE)
    }
    d <- tibble::tibble(iso3 = ans[[2]]$countryiso3code, year = as.integer(ans[[2]]$date),
                        value = ans[[2]]$value, indicator_name = ans[[2]]$indicator$value) |>
      dplyr::filter(!is.na(value)) |>
      dplyr::slice_max(year, n = 1, by = iso3)
    require_all_countries(d$iso3, paste("World Bank", code))
    dplyr::transmute(d, iso3, variable = variable, value, year, indicator_code = code, indicator_name,
                     database_updated = ans[[1]]$lastupdated)
  }) |>
    dplyr::arrange(match(variable, WORLD_BANK_INDICATORS$variable), match(iso3, LAC_ISO3))
}

# ── Section 8: ILO social protection coverage ─────────────────────────────────

fetch_social_protection <- function(src_dir) {
  file <- download_source(register_row("ilo")$url, file.path(src_dir, "ilostat_sdg_0131.csv"))
  d <- readr::read_csv(file, show_col_types = FALSE) |>
    dplyr::filter(ref_area %in% LAC_ISO3, sex == "SEX_T", classif1 == "SOC_CONTIG_TOTAL",
                  !is.na(obs_value)) |>
    dplyr::slice_max(time, n = 1, by = ref_area) |>
    dplyr::transmute(iso3 = ref_area, social_protection_pct = obs_value, year = as.integer(time),
                     ilo_source_code = source)
  require_all_countries(d$iso3, "ILO social protection")
  dplyr::arrange(d, match(iso3, LAC_ISO3))
}

# ── Section 9: newer INFORM values ───────────────────────────────────────────
# The files have no hazard scores, so they cannot replace the 2025 workbook. They are used
# only to test how far the results depend on the data edition.

# The indicator file gives E-1 twice per country under one name: the score itself (0 to 1) and
# INFORM's rescaled value (0 to 10, 10 is worst). INFORM rescales from 0.15 to 1 (limits in the
# sheet "Lack of Coping Capacity" of the 2025 workbook), so the score can be told from the other.
pick_e1_score <- function(pair) {
  rescaled <- function(x) round(pmin(pmax((1 - x) / (1 - 0.15) * 10, 0), 10), 1)
  is_score <- pair <= 1 & abs(rev(pair) - rescaled(pair)) < 0.11
  if (length(pair) != 2 || sum(is_score) != 1) {
    stop("INFORM indicator file: E-1 score not recognised in ", paste(pair, collapse = ", "), call. = FALSE)
  }
  round(pair[is_score], 4)
}

fetch_inform_update <- function(src_dir) {
  trend_file     <- download_source(register_row("inform_trend")$url, file.path(src_dir, "inform_risk_index_trends.csv"))
  indicator_file <- download_source(register_row("inform_indicators")$url, file.path(src_dir, "inform_risk_index.csv"))
  trend <- readr::read_csv(trend_file, show_col_types = FALSE) |>
    dplyr::filter(Iso3 %in% LAC_ISO3, GNAYear == max(GNAYear), IndicatorId %in% c("VU", "CC")) |>
    dplyr::select(iso3 = Iso3, year = GNAYear, IndicatorId, IndicatorScore) |>
    tidyr::pivot_wider(names_from = IndicatorId, values_from = IndicatorScore)
  e1 <- readr::read_csv(indicator_file, show_col_types = FALSE) |>
    dplyr::filter(Iso3 %in% LAC_ISO3, startsWith(IndicatorName, "SFM Indicator E-1 Score")) |>
    dplyr::group_by(iso3 = Iso3) |>
    dplyr::summarise(sendai_e1_score = pick_e1_score(IndicatorScore))
  require_all_countries(trend$iso3, "INFORM trend file")
  dplyr::left_join(trend, e1, by = "iso3") |>
    dplyr::select(iso3, year, vulnerability = VU, lack_coping_capacity = CC, sendai_e1_score) |>
    dplyr::arrange(match(iso3, LAC_ISO3))
}

# ── Refresh and check ─────────────────────────────────────────────────────────

FETCHERS <- list(
  "countries_lac.csv"         = list(fun = fetch_countries,         ids = c("m49", "ccrif")),
  "inform_lac.csv"            = list(fun = fetch_inform,            ids = "inform"),
  "inform_update_lac.csv"     = list(fun = fetch_inform_update,     ids = c("inform_trend", "inform_indicators")),
  "inform_cc_lac.csv"         = list(fun = fetch_inform_cc,         ids = "inform_cc"),
  "thinkhazard_lac.csv"       = list(fun = fetch_thinkhazard,       ids = "thinkhazard"),
  "volcano_lac.csv"           = list(fun = fetch_volcano,           ids = "volcano"),
  "gmw_lac.csv"               = list(fun = fetch_gmw,               ids = "gmw"),
  "worldbank_lac.csv"         = list(fun = fetch_worldbank,         ids = "worldbank"),
  "social_protection_lac.csv" = list(fun = fetch_social_protection, ids = "ilo")
)

#' Download everything and rewrite the raw files.
#' src_dir keeps the original downloads (not committed); out_dir receives the CSV files.
refresh_raw_data <- function(src_dir = here::here("data/raw/source"),
                             out_dir = here::here("data/raw")) {
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("Refreshing from the sources needs the package readxl.", call. = FALSE)
  }
  tables <- lapply(FETCHERS, function(f) f$fun(src_dir))
  for (name in names(tables)) {
    readr::write_csv(tables[[name]], file.path(out_dir, name), na = "")
    message("Wrote ", nrow(tables[[name]]), " rows to ", name)
  }
  register <- dplyr::select(SOURCE_REGISTER, -sha256_fixed)
  register$retrieved <- as.character(Sys.Date())
  register$sha256    <- SOURCE_REGISTER$sha256_fixed
  single <- c(ilo = "ilostat_sdg_0131.csv", m49 = "m49.html", ccrif = "ccrif_members.html",
              inform_trend = "inform_risk_index_trends.csv", inform_indicators = "inform_risk_index.csv")
  for (id in names(single)) {
    register$sha256[register$id == id] <-
      digest::digest(file = file.path(src_dir, single[[id]]), algo = "sha256")
  }
  register$sha256[is.na(register$sha256)] <- "several API answers, not fixed"
  register$used_in <- vapply(register$id, function(i) {
    paste(names(FETCHERS)[vapply(FETCHERS, function(f) i %in% f$ids, logical(1))], collapse = "; ")
  }, character(1))
  readr::write_csv(register, file.path(out_dir, "SOURCES.csv"), na = "")
  invisible(tables)
}

#' Check the committed files without downloading anything
check_raw_data <- function(dir = here::here("data/raw")) {
  for (name in c(RAW_FILES, "SOURCES.csv")) {
    path <- file.path(dir, name)
    if (!file.exists(path)) {
      stop("Missing ", name, ". Run: Rscript R/01_fetch.R --refresh", call. = FALSE)
    }
    if (name %in% c("SOURCES.csv", "worldbank_lac.csv")) next
    require_all_countries(readr::read_csv(path, show_col_types = FALSE)$iso3, name)
  }
  message("01_fetch.R: all ", length(RAW_FILES), " raw files present for ", length(LAC_ISO3), " countries.")
  invisible(TRUE)
}

if (sys.nframe() == 0L) {
  if ("--refresh" %in% commandArgs(trailingOnly = TRUE)) refresh_raw_data()
  check_raw_data()
}
