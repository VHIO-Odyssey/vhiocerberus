env_ok <- c(
  VHIO_SQL_SERVER_USER = "env_user",
  VHIO_SQL_SERVER_PASSWORD = "env_password",
  VHIO_SQL_SERVER_IP = "env.server"
)

# Runs the function with a connection that must never be opened
run_explore <- function(...) {
  testthat::with_mocked_bindings(
    explore_oncoclinical_treatments(...),
    connect_to_vhio_database = function(...) stop("should not connect")
  )
}

test_that("requires project and fails before connecting", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  withr::local_envvar(env_ok)

  expect_error(run_explore(), "project")
})

test_that("rejects an invalid project before connecting", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  withr::local_envvar(env_ok)

  expect_error(run_explore("not_a_project"), "not_a_project")
})

test_that("rejects more than one project before connecting", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  withr::local_envvar(env_ok)

  expect_error(run_explore(oncoclinical_projects()[1:2]), "must be a string")
})

test_that("fails before connecting if settings are missing", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  withr::local_envvar(c(
    VHIO_SQL_SERVER_USER = NA,
    VHIO_SQL_SERVER_PASSWORD = NA,
    VHIO_SQL_SERVER_IP = NA
  ))

  expect_error(run_explore(oncoclinical_projects()[1]), "VHIO_SQL_SERVER")
})
