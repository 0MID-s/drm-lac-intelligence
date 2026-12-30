library(testthat)

# Paths relative to this file: test_file() sets the working directory to its folder.
# app.R is sourced without tryCatch: if a package is missing, the run must stop with that
# message and not with "could not find function" in every test below.
options(shiny.testmode = TRUE)
source("../../app.R", chdir = TRUE)

base    <- scenario_data(scores_full, "baseline")
markers <- function(p) Filter(function(t) identical(t$mode, "markers"), p$x$data)
n_points <- function(p) sum(vapply(markers(p), function(t) length(t$x), integer(1)))

test_that("risk matrix shows every country that has a value in the scenario", {
  expect_s3_class(build_scatter_plot(base), "plotly")
  expect_equal(n_points(build_scatter_plot(base)), 27)
  expect_equal(n_points(build_scatter_plot(scenario_data(scores_full, "rcp85_2050"))), 26)
})

test_that("risk matrix: no point lies outside the fixed axis range, and regions have a legend", {
  for (s in SCENARIOS) {
    d <- scenario_data(scores_full, s)
    expect_true(all(d$hazard_selected > 1.5 & d$hazard_selected < 8, na.rm = TRUE))
    expect_true(all(d$social > 1.5 & d$social < 8))
  }
  expect_setequal(vapply(markers(build_scatter_plot(base)), function(t) t$name, ""), names(REGION_COLOURS))
})

test_that("risk matrix uses the region colours of the report", {
  rgb_of <- function(hex) paste(grDevices::col2rgb(hex), collapse = ",")
  for (t in markers(build_scatter_plot(base))) {
    shown <- paste(strsplit(gsub("rgba?\\(|\\)", "", t$marker$color[1]), ",")[[1]][1:3], collapse = ",")
    expect_equal(shown, rgb_of(REGION_COLOURS[[t$name]]), info = t$name)
  }
})

test_that("risk matrix marks the selected country with one extra ring", {
  expect_length(markers(build_scatter_plot(base, "HTI")), 4)
})

test_that("country profile always holds the average and adds the chosen countries", {
  expect_length(build_radar_plot(base)$x$data, 1)
  expect_length(build_radar_plot(base, "", "")$x$data, 1)
  p <- build_radar_plot(base, "Haiti", "Peru")
  expect_length(p$x$data, 3)
  hti <- base[base$iso3 == "HTI", ]
  expect_equal(as.numeric(p$x$data[[2]]$r),
               c(hti$hazard_exposure_score, hti$vulnerability, hti$lack_coping_capacity,
                 10 - hti$ews_enablers_score, 10 - hti$recovery_readiness_score, hti$hazard_exposure_score))
})

test_that("country profile leaves out an axis without data instead of drawing zero", {
  t <- build_radar_plot(base, "Honduras")$x$data[[2]]
  expect_false("Early-warning shortfall" %in% t$theta)
  expect_length(t$r, 5)                       # four axes and the closing point
  expect_match(t$name, "no E-1 score")
  atg <- build_radar_plot(scenario_data(scores_full, "rcp85_2050"), "Antigua and Barbuda")$x$data[[2]]
  expect_false("Hazard and exposure" %in% atg$theta)
  expect_match(atg$name, "no projection")
})

test_that("dashboard and report use the same colours", {
  env <- new.env()
  sys.source(file.path("..", "..", "..", "shared", "R", "viz_utils.R"), envir = env)
  suppressPackageStartupMessages(
    sys.source(file.path("..", "..", "..", "R", "03_visualise.R"), envir = env))
  expect_identical(RISK_CLASS_COLOURS, env$RISK_CLASS_COLOURS)
  expect_identical(REGION_COLOURS, env$REGION_COLOURS)
})

test_that("server: every output renders for each scenario and a selected country", {
  shiny::testServer(server, {
    for (s in SCENARIOS) {
      session$setInputs(scenario = s, country_select = "Haiti", country2_select = "Honduras")
      expect_equal(scores_reactive()$risk_selected, scores_full[[paste0("risk_", s)]])
      expect_equal(selected_iso(), "HTI")
      expect_no_error(output$map)
      expect_no_error(output$scatter)
      expect_no_error(output$radar)
    }
    session$setInputs(country_select = "")
    expect_equal(selected_iso(), "")
  })
})
