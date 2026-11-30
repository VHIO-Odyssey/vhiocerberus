env_ok <- c(
  VHIO_SQL_SERVER_USER = "env_user",
  VHIO_SQL_SERVER_PASSWORD = "env_password",
  VHIO_SQL_SERVER_IP = "env.server"
)

# Treatments as returned by extract_ordered_treatment() for one patient
toy_treatments <- function(
  start = c("2020-01-01", "2020-04-01"),
  end = c("2020-03-01", "2020-06-01"),
  pd = c(NA_character_, "2020-05-15")
) {
  tibble::tibble(
    dem_sap = 1,
    project = "p",
    event_arm = 0,
    repeating_instance = seq_along(start),
    order = seq_along(start),
    setting_label = c("1L", "2L")[seq_along(start)],
    ttm_startdate = as.Date(start),
    ttm_enddate = as.Date(end),
    ttm_pddate = as.Date(pd)
  )
}

toy_oncopharma <- function(oral = character(), iv = character()) {
  list(
    Treatments_Oral = tibble::tibble(
      sap = rep(1, length(oral)),
      ttm_date = oral
    ),
    Treatments_Intravenous = tibble::tibble(
      sap = rep(1, length(iv)),
      ttm_administration_date = iv
    )
  )
}

# Runs plot_oncoclinical_treatments() without any database. `disconnected`
# is an environment that counts the calls to DBI::dbDisconnect().
run_plot <- function(
  ...,
  treatments = toy_treatments(),
  oncopharma = toy_oncopharma(oral = "2020-05-01"),
  disconnected = new.env()
) {
  disconnected$n <- 0
  withr::local_envvar(env_ok)
  testthat::local_mocked_bindings(
    connect_to_vhio_database = function(server, user, password, database) {
      database
    },
    resolve_patient_project = function(patient, project, connection) {
      if (is.null(project)) "p" else project
    },
    extract_ordered_treatment = function(project, patients, connection) {
      treatments
    }
  )
  testthat::local_mocked_bindings(
    dbDisconnect = function(conn, ...) {
      disconnected$n <- disconnected$n + 1
      invisible(TRUE)
    },
    .package = "DBI"
  )
  testthat::local_mocked_bindings(
    tbl = function(src, from, ...) oncopharma[[from]],
    .package = "dplyr"
  )

  plot_oncoclinical_treatments(...)
}

test_that("requires patient", {
  expect_error(run_plot(), "patient")
})

test_that("rejects more than one patient", {
  expect_error(run_plot(c(1, 2)), "single patient identifier")
})

test_that("rejects an invalid project before connecting", {
  withr::local_envvar(env_ok)
  testthat::local_mocked_bindings(
    connect_to_vhio_database = function(...) stop("should not connect")
  )

  expect_error(
    plot_oncoclinical_treatments(1, project = "not_a_project"),
    "not_a_project"
  )
})

test_that("fails before connecting if settings are missing", {
  withr::local_envvar(c(
    VHIO_SQL_SERVER_USER = NA,
    VHIO_SQL_SERVER_PASSWORD = NA,
    VHIO_SQL_SERVER_IP = NA
  ))
  testthat::local_mocked_bindings(
    connect_to_vhio_database = function(...) stop("should not connect")
  )

  expect_error(plot_oncoclinical_treatments(1), "VHIO_SQL_SERVER")
})

test_that("returns a ggplot that can be built", {
  p <- run_plot(1)

  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("closes both connections", {
  disconnected <- new.env()
  run_plot(1, disconnected = disconnected)

  expect_equal(disconnected$n, 2)
})

test_that("closes both connections when it aborts", {
  disconnected <- new.env()

  expect_error(
    run_plot(
      1,
      treatments = toy_treatments()[0, ],
      disconnected = disconnected
    ),
    "no treatments"
  )
  expect_equal(disconnected$n, 2)
})

test_that("aborts if the patient has no treatment dates anywhere", {
  no_dates <- toy_treatments(
    start = c(NA_character_, NA_character_),
    end = c(NA_character_, NA_character_),
    pd = c(NA_character_, NA_character_)
  )

  expect_error(
    run_plot(1, treatments = no_dates, oncopharma = toy_oncopharma()),
    "no treatment dates"
  )
})

test_that("draws without dates in OncoClinical if OncoPharma has some", {
  no_dates <- toy_treatments(
    start = c(NA_character_, NA_character_),
    end = c(NA_character_, NA_character_),
    pd = c(NA_character_, NA_character_)
  )

  expect_s3_class(run_plot(1, treatments = no_dates), "ggplot")
})

test_that("the caption tells whether OncoPharma has treatments", {
  with_op <- run_plot(1, oncopharma = toy_oncopharma(oral = "2020-05-01"))
  without_op <- run_plot(1, oncopharma = toy_oncopharma())

  expect_match(ggplot2::get_labs(with_op)$caption, "OncoPharma range")
  expect_match(
    ggplot2::get_labs(without_op)$caption,
    "No OncoPharma treatments"
  )
})

test_that("uses both oral and intravenous OncoPharma dates", {
  p <- run_plot(
    1,
    oncopharma = toy_oncopharma(oral = "2020-02-01", iv = "2021-01-01")
  )
  # The first layer is the gray band of the OncoPharma range
  band <- ggplot2::ggplot_build(p)$data[[1]]

  expect_equal(band$xmin, as.numeric(as.Date("2020-02-01")))
  expect_equal(band$xmax, as.numeric(as.Date("2021-01-01")))
})

test_that("plot_title controls the title", {
  expect_equal(
    ggplot2::get_labs(run_plot(1))$title,
    "Patient 1 from project p"
  )
  project <- oncoclinical_projects()[2]
  expect_equal(
    ggplot2::get_labs(run_plot(1, project = project))$title,
    paste("Patient 1 from project", project)
  )
  expect_null(ggplot2::get_labs(run_plot(1, plot_title = FALSE))$title)
})

test_that("treatments whose start is after their end get another line type", {
  swapped <- toy_treatments(
    start = c("2020-03-01", "2020-04-01"),
    end = c("2020-01-01", "2020-06-01")
  )
  built <- ggplot2::ggplot_build(run_plot(1, treatments = swapped))
  segments <- built$data[[2]]

  expect_equal(dplyr::n_distinct(segments$linetype), 2)
})
