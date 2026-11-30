demographics <- tibble::tibble(
  dem_sap = c(5, 1, 3, 1, 9, 2),
  project = c("p", "p", "p", "p", "other", "q")
)

run_list <- function(project, data = demographics) {
  testthat::with_mocked_bindings(
    list_project_patients(project, connection = NULL),
    select_oncoclinical_tbl = function(tbl, ..., .connection) data
  )
}

test_that("returns the patients of the project, unique and sorted", {
  expect_equal(run_list("p"), c(1, 3, 5))
})

test_that("does not return patients of other projects", {
  expect_equal(run_list("other"), 9)
  expect_false(9 %in% run_list("p"))
})

test_that("returns an empty vector for a project without patients", {
  expect_length(run_list("not_a_project"), 0)
})

test_that("keeps the type of the identifier", {
  as_character <- dplyr::mutate(demographics, dem_sap = as.character(dem_sap))

  expect_equal(run_list("p", as_character), c("1", "3", "5"))
})

test_that("uses the project argument and not the project column", {
  # `project` is both a column and an argument: the argument must win
  expect_equal(run_list("q"), 2)
})
