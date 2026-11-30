# vhiocerberus 0.2.0

## New functions

* `plot_oncoclinical_treatments()` draws the treatment timeline of a single
  patient: one segment per treatment, split into one panel per event arm, with
  the progression date marked. A gray band shows the range of dates of the
  patient's OncoPharma treatments so both sources can be compared. Treatments
  whose start date is after their end date are drawn with a different line
  type. `project` is resolved from the patient when it is `NULL`, and
  `plot_title` controls whether the title is shown.

* `explore_oncoclinical_treatments()` opens a Shiny app with a selector of the
  patients of a project, which draws their timeline with
  `plot_oncoclinical_treatments()`. It requires the `shiny` and `bslib`
  packages.

## Changes

* The completeness verification `ocv_cm1` now compares the last administration
  in OncoPharma with the last instance of the most recent event arm of each
  patient (by `reference_date`), instead of the last instance of every event
  arm. Patients whose most recent instance is ongoing (no `ttm_enddate`) are
  no longer flagged.

## Other

* `ggplot2` and `forcats` are now imported; `shiny` and `bslib` are suggested.

# vhiocerberus 0.1.0

First release of vhiocerberus, a package that runs automated quality checks on
the databases hosted in the VHIO data lake. This version covers the
OncoClinical database.

## Functions

* `verify_oncoclinical_data()` connects to the OncoClinical and OncoPharma
  databases and runs every verification enabled for a project. It can verify
  all the patients of the project or a subset (`patients`). A verification that
  fails to run does not stop the others: it is reported and its result is
  `NULL`. Patients without a record in the project are ignored with a warning.
  It returns a tibble with one row per verification, its number of issues and
  the issues found.

  The package code contains no credentials or server address. The arguments
  `user`, `password` and `server` default to `NULL`, in which case they are read
  from the environment variables `VHIO_SQL_SERVER_USER`,
  `VHIO_SQL_SERVER_PASSWORD` and `VHIO_SQL_SERVER_IP` (e.g. defined in
  `~/.Renviron`). An explicit argument takes precedence. A missing setting
  aborts before any connection is opened.

* `report_oncoclinical_verifications()` writes the result of
  `verify_oncoclinical_data()` to an Excel workbook, with a project
  information sheet, a summary of the verifications, a sheet with all the issues
  ordered by patient, and one sheet per verification with issues. The summary
  links to each verification sheet and each sheet links back to the summary.

* `oncoclinical_projects()` lists the projects for which verifications are
  available: `breast`, `crc`, `ge`, `larc_net`, `prostate`, `sarcomas`, `uitm`
  and `upgi`.

## Data

* `oncoclinical_verifications` is a table with the 29 verification rules
  (28 of plausibility and 1 of completeness), their description and the
  projects to which each one applies.

## Other

* Attaching the package prints a startup banner with the package version.
