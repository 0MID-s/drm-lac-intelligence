library(testthat)
library(here)
here::i_am("drm-lac-intelligence.Rproj")

html_path <- here::here("report/drm_intelligence_report.html")
html      <- paste(readLines(html_path, warn = FALSE), collapse = "\n")
page      <- xml2::read_html(html_path)
scores    <- readr::read_csv(here::here("data/processed/scores_intermediate.csv"), show_col_types = FALSE, na = "")
readme    <- readLines(here::here("README.md"), warn = FALSE)
two       <- function(x) ifelse(is.na(x), "\u2013", formatC(x, format = "f", digits = 2))

main_text <- gsub("\\s+", " ", xml2::xml_text(xml2::xml_find_first(page, "//main")))
SCOPE     <- "flood, drought, malaria and dengue"

table_with <- function(header) {
  for (t in xml2::xml_find_all(page, "//table")) {
    rows <- lapply(xml2::xml_find_all(t, ".//tr"), function(r) trimws(xml2::xml_text(xml2::xml_find_all(r, "./th|./td"))))
    if (header %in% rows[[1]]) return(stats::setNames(as.data.frame(do.call(rbind, rows[-1])), rows[[1]]))
  }
  stop("no table with column ", header)
}

test_that("the committed report shows the committed scores", {
  t <- table_with("Risk, baseline")
  s <- scores[match(t$Country, scores$country), ]
  expect_equal(nrow(t), 27)
  expect_false(anyNA(s$iso3))
  expect_identical(t$`Risk, baseline`, paste0(two(s$risk_baseline), " (", s$risk_class_baseline, ")"))
  expect_identical(t$`Risk, RCP4.5 2050`, two(s$risk_rcp45_2050))
  expect_identical(t$`Risk, RCP8.5 2050`, two(s$risk_rcp85_2050))
})

test_that("the report is one file: nothing is loaded from the web, no local paths", {
  expect_false(grepl("<script[^>]+src=\"https?://", html))
  expect_false(grepl("cdn.jsdelivr|cdnjs|googleapis", html))
  expect_false(grepl("/Users/|/home/", html))
  expect_lt(file.size(html_path), 10e6)
})

test_that("the report text has no failed calculation", {
  text <- xml2::xml_text(xml2::xml_find_first(page, "//main"))
  expect_false(grepl("\\bNaN\\b|\\bInf\\b|\\bNULL\\b|\\bNA\\b", text))
})

test_that("the results table in the README matches the scores", {
  rows <- strsplit(grep("^\\| (Haiti|Honduras|Guatemala|Nicaragua|Venezuela) \\|", readme, value = TRUE), " *\\| *")
  expect_length(rows, 5)
  for (r in rows) {
    s <- scores[scores$country == r[2], ]
    expect_identical(r[3:6], c(two(s$risk_baseline), two(s$risk_rcp45_2050), two(s$risk_rcp85_2050), s$risk_class_baseline))
  }
})

test_that("report and README name the countries that are High in every sensitivity test", {
  sens    <- readr::read_csv(here::here("data/processed/sensitivity.csv"), show_col_types = FALSE)
  always  <- scores$country[scores$iso3 %in% Reduce(intersect, strsplit(sens$high_countries, " "))]
  named   <- function(line) scores$country[vapply(scores$country, grepl, logical(1), x = line, fixed = TRUE)]
  in_md   <- sub(".*stay High or above in every sensitivity test:", "", grep("stay High or above in every sensitivity test:", readme, value = TRUE))
  bullets <- xml2::xml_text(xml2::xml_find_all(page, "//main//li"))
  in_html <- sub(".*are High or above in every sensitivity test:", "", grep("are High or above in every sensitivity test:", bullets, value = TRUE))
  expect_length(in_md, 1)
  expect_length(in_html, 1)
  expect_setequal(named(in_md), always)
  expect_setequal(named(in_html), always)
})

test_that("report and README give the projected change under both methods", {
  s   <- scores[!is.na(scores$risk_rcp85_2050) & scores$risk_rcp85_2050 > scores$risk_baseline, ]
  g   <- function(x) (10 - x) / 10 * 9 + 1
  alt <- (10 - g(s$hazard_exposure_score) * (g(s$cc_ha_rcp85_2050) / g(s$cc_ha_baseline))^2) / 9 * 10
  largest_pub <- two(max(s$risk_rcp85_2050 - s$risk_baseline))
  largest_alt <- two(max((alt * s$vulnerability * s$lack_coping_capacity)^(1 / 3) - s$risk_baseline))
  offsets <- function(he) sum(he * (s$vulnerability - 0.5) <= s$hazard_exposure_score * s$vulnerability)
  text <- gsub("\\s+", " ", xml2::xml_text(xml2::xml_find_first(page, "//main")))
  expect_match(text, sprintf("Under RCP8.5, risk around 2050 rises in %d countries through %s.", nrow(s), SCOPE), fixed = TRUE)
  expect_match(text, sprintf("would offset the rise in %d of them.", offsets(s$hazard_exposure_rcp85_2050)), fixed = TRUE)
  expect_match(text, sprintf("it would do so in only %d, and Haiti is not among them", offsets(alt)), fixed = TRUE)
  expect_match(text, sprintf("the largest rise under RCP8.5 is %s points instead of %s", largest_alt, largest_pub), fixed = TRUE)
  line <- grep("The projected change to 2050 from", readme, value = TRUE)
  expect_match(line, sprintf("at most %s points under RCP8.5", largest_pub), fixed = TRUE)
  expect_match(line, sprintf("the largest rise is %s.", largest_alt), fixed = TRUE)
})

test_that("report and README say which INFORM edition is used and what the newer files change", {
  sens    <- readr::read_csv(here::here("data/processed/sensitivity.csv"), show_col_types = FALSE)
  rho     <- two(sens$spearman[sens$kind == "edition"])
  risk    <- (scores$hazard_exposure_score * scores$vulnerability_update * scores$lack_coping_capacity_update)^(1 / 3)
  classes <- c("Very Low", "Low", "Medium", "High", "Very High")[findInterval(round(risk, 1) + 1e-9, c(2.2, 3.2, 5.1, 6.9)) + 1]
  i       <- which(classes != scores$risk_class_baseline)
  changes <- sprintf("%s (%s to %s)", scores$country[i], scores$risk_class_baseline[i], classes[i])
  md      <- paste(readme, collapse = " ")
  for (text in c(main_text, md)) {
    expect_match(text, "The main result uses the INFORM Risk Index 2025, version 0.7.0 of 31 March 2025", fixed = TRUE)
    expect_match(text, "no combined score per hazard", fixed = TRUE)
    expect_match(text, "only as a (sensitivity )?test")
    expect_match(text, paste("the rank correlation with the main result is", rho), fixed = TRUE)
    for (change in changes) expect_match(text, change, fixed = TRUE)
  }
  expect_length(i, 3)
  expect_match(grep("change class: ", readme, value = TRUE), "^- Three countries")
})

test_that("every scenario statement says what the projections change", {
  outside <- "[not(ancestor::section[@id='climate-scenarios-to-2050'])]"
  nodes   <- xml2::xml_find_all(page, paste0("//main//", c("li", "p", "caption", "figcaption"), outside, collapse = " | "))
  hits    <- grep("under RCP|2050 (columns|rows)|around 2050", gsub("\\s+", " ", xml2::xml_text(nodes)), value = TRUE)
  expect_gte(length(hits), 4)
  expect_identical(hits[!grepl(SCOPE, hits, fixed = TRUE)], character(0))
  section <- xml2::xml_text(xml2::xml_find_first(page, "//section[@id='climate-scenarios-to-2050']"))
  for (x in c("Today.s level", "2030 to 2069 for river flood", "2036 to 2065 for drought", "2040 to 2069 for malaria and dengue")) {
    expect_match(section, x)
  }
  lines <- grep("under RCP|2050 columns", readme, value = TRUE)
  expect_gte(length(lines), 4)
  expect_identical(lines[!grepl(SCOPE, lines, fixed = TRUE)], character(0))
})
