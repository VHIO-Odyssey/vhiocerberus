# Runs ocv_cm1() with raw treatments and OncoPharma tables given as tibbles
run_cm1 <- function(raw, oncopharma_tables) {
  raw <- raw |>
    dplyr::mutate(
      form = "antineoplasic_therapy",
      repeating_instance = dplyr::row_number(),
      .after = "event_arm"
    )

  testthat::with_mocked_bindings(
    testthat::with_mocked_bindings(
      ocv_cm1("p", NULL, NULL, "fake_oncopharma"),
      select_oncoclinical_tbl = function(tbl, ..., .connection) raw
    ),
    tbl = function(src, from, ...) oncopharma_tables[[from]],
    .package = "dplyr"
  )
}

op_tables <- function(oral = NA_character_, iv = NA_character_, sap = 1) {
  list(
    Treatments_Oral = tibble::tibble(sap = sap, ttm_date = oral),
    Treatments_Intravenous = tibble::tibble(
      sap = sap,
      ttm_administration_date = iv
    )
  )
}

test_that("an older finished arm is not compared when a newer arm is ongoing", {
  raw <- dplyr::bind_rows(
    met_row(1, start = "2020-01-01", end = "2020-02-01", event_arm = 0),
    met_row(1, start = "2020-05-01", end = NA_character_, event_arm = 1)
  )

  issues <- run_cm1(raw, op_tables(oral = "2020-06-01"))

  expect_equal(nrow(issues), 0)
})

test_that("the most recent arm decides and is the one reported", {
  raw <- dplyr::bind_rows(
    met_row(1, start = "2020-01-01", end = "2020-02-01", event_arm = 0),
    met_row(1, start = "2020-03-01", end = "2020-04-01", event_arm = 1)
  )

  issues <- run_cm1(raw, op_tables(oral = "2020-06-01"))

  expect_equal(nrow(issues), 1)
  expect_equal(issues$event_arm, 1)
})

test_that("reports one issue per patient even with several arms", {
  raw <- dplyr::bind_rows(
    met_row(1, start = "2020-01-01", end = "2020-02-01", event_arm = 0),
    met_row(1, start = "2020-03-01", end = "2020-04-01", event_arm = 1)
  )

  issues <- run_cm1(raw, op_tables(oral = "2020-06-01"))

  expect_equal(dplyr::n_distinct(issues$dem_sap), nrow(issues))
})

test_that("arms with fewer instances are not discarded", {
  # `order` restarts in each arm. Arm 0 has 2 instances and arm 1 only 1, but
  # arm 1 is the most recent and must be the one reported.
  raw <- dplyr::bind_rows(
    met_row(1, start = "2020-01-01", end = "2020-02-01", event_arm = 0),
    met_row(2, start = "2020-02-15", end = "2020-03-01", event_arm = 0),
    met_row(1, start = "2020-04-01", end = "2020-05-01", event_arm = 1)
  )

  issues <- run_cm1(raw, op_tables(oral = "2020-06-01"))

  expect_equal(nrow(issues), 1)
  expect_equal(issues$event_arm, 1)
})

test_that("the last instance by order decides, even if its date is earlier", {
  # Instance 2 is the last by order but starts before instance 1 (line numbers
  # take precedence over dates). It is ongoing, so the patient is not flagged
  # even though instance 1 ended before the OncoPharma administration.
  raw <- dplyr::bind_rows(
    met_row(1, start = "2020-03-01", end = "2020-04-01", event_arm = 0),
    met_row(2, start = "2020-01-01", end = NA_character_, event_arm = 0)
  )

  issues <- run_cm1(raw, op_tables(oral = "2020-06-01"))

  expect_equal(nrow(issues), 0)
})

test_that("an arm whose last instance has no dates is skipped, not replaced", {
  # Instance 2 has no start, end nor progression date, so it has no
  # reference_date. The arm does not count instead of falling back to
  # instance 1, which would be flagged.
  raw <- dplyr::bind_rows(
    met_row(1, start = "2020-01-01", end = "2020-02-01", event_arm = 0),
    met_row(2, start = NA_character_, end = NA_character_, event_arm = 0)
  )

  issues <- run_cm1(raw, op_tables(oral = "2020-06-01"))

  expect_equal(nrow(issues), 0)
})

test_that("a patient with an ongoing most recent instance is not flagged", {
  raw <- met_row(1, start = "2020-01-01", end = NA_character_)

  issues <- run_cm1(raw, op_tables(oral = "2020-06-01"))

  expect_equal(nrow(issues), 0)
})

test_that("does not flag an end date on or after the last administration", {
  raw <- met_row(1, start = "2020-01-01", end = "2020-06-01")

  expect_equal(nrow(run_cm1(raw, op_tables(oral = "2020-06-01"))), 0)
  expect_equal(nrow(run_cm1(raw, op_tables(oral = "2020-05-01"))), 0)
})

test_that("takes the latest administration of oral and intravenous", {
  raw <- met_row(1, start = "2020-01-01", end = "2020-03-01")

  issues <- run_cm1(
    raw,
    op_tables(oral = "2020-02-01", iv = "2020-04-01")
  )

  expect_equal(nrow(issues), 1)
})

test_that("does not flag a patient without OncoPharma treatments", {
  # Patient 2 has OncoPharma data (and passes), patient 1 has none
  raw <- dplyr::bind_rows(
    met_row(1, start = "2020-01-01", end = "2020-03-01", dem_sap = 1),
    met_row(1, start = "2020-01-01", end = "2020-06-01", dem_sap = 2)
  )

  issues <- run_cm1(raw, op_tables(sap = 2, oral = "2020-06-01"))

  expect_equal(nrow(issues), 0)
})
