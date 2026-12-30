library(testthat)
library(here)
here::i_am("drm-lac-intelligence.Rproj")

html_path <- here::here("report/drm_intelligence_report.html")
html      <- paste(readLines(html_path, warn = FALSE), collapse = "\n")
page      <- xml2::read_html(html_path)
scores    <- readr::read_csv(here::here("data/processed/scores_intermediate.csv"), show_col_types = FALSE, na = "")
readme    <- readLines(here::here("README.md"), warn = FALSE)
two       <- function(x) ifelse(is.na(x), "\u2013", formatC(x, format = "f", digits = 2))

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
