demographics <- tibble::tibble(
  dem_sap = c(1, 2, 2, 3),
  project = c("p", "p", "q", "other")
)

run_resolve <- function(patient, project = NULL) {
  testthat::with_mocked_bindings(
    resolve_patient_project(patient, project, connection = NULL),
    select_oncoclinical_tbl = function(tbl, ..., .connection) demographics
  )
}

test_that("resolves the only project of a patient when project is NULL", {
  expect_equal(run_resolve(1), "p")
  expect_equal(run_resolve(3), "other")
})

test_that("aborts if the patient is in several projects and project is NULL", {
  expect_error(run_resolve(2), "is in 2 projects")
})

test_that("the error for several projects lists them and suggests project", {
  expect_error(run_resolve(2), "\"p\"")
  expect_error(run_resolve(2), "\"q\"")
  expect_error(run_resolve(2), "project")
})

test_that("returns the given project if the patient is in it", {
  expect_equal(run_resolve(1, "p"), "p")
  expect_equal(run_resolve(2, "p"), "p")
  expect_equal(run_resolve(2, "q"), "q")
})

test_that("aborts if the patient is not in the given project", {
  expect_error(run_resolve(1, "q"), "not found in project")
  expect_error(run_resolve(3, "p"), "not found in project")
})

test_that("the error for a wrong project says where the patient is", {
  expect_error(run_resolve(3, "p"), "other")
})

test_that("aborts if the patient is not in any project", {
  expect_error(run_resolve(99), "not found in any project")
  expect_error(run_resolve(99, "p"), "not found in any project")
})

test_that("works with a character identifier", {
  expect_equal(run_resolve("1"), "p")
})
