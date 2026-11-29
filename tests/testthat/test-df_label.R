## Test 1: xportr_df_label: error when metadata is not set ----
test_that("df_label Test 1: xportr_df_label: error when metadata is not set", {
  adsl <- minimal_table()

  expect_error(
    xportr_df_label(adsl),
    regexp = "Must be of type 'data.frame', 'Metacore' or set via 'xportr_metadata\\(\\)'"
  )
})

## Test 2: xportr_df_label: error when domain is not found in metadata (#262) ----
test_that("df_label Test 2: xportr_df_label: error when domain is not found in metadata", {
  adsl <- minimal_table()
  metadata <- data.frame(
    dataset = "adae",
    label = "Adverse Events Analysis"
  )

  expect_error(
    xportr_df_label(adsl, metadata, domain = "adsl"),
    regexp = "Domain 'adsl' was not found in the 'dataset' column of the dataset metadata"
  )
})

## Test 3: xportr_df_label: error suggests correct case when domain case differs (#333) ----
test_that("df_label Test 3: xportr_df_label: error suggests correct case when domain case differs", {
  adsl <- minimal_table()
  metadata <- data.frame(
    dataset = c("ADSL", "ADAE"),
    label = c("Subject-Level Analysis", "Adverse Events Analysis")
  )

  expect_error(
    xportr_df_label(adsl, metadata, domain = "adsl"),
    regexp = "Did you mean 'ADSL'\\?"
  )
})

## Test 4: xportr_df_label: error when domain matches more than one row ----
test_that("df_label Test 4: xportr_df_label: error when domain matches more than one row", {
  adsl <- minimal_table()
  metadata <- data.frame(
    dataset = c("adsl", "adsl", "adae"),
    label = c("Subject-Level Analysis", "Subject Level", "Adverse Events Analysis")
  )

  expect_error(
    xportr_df_label(adsl, metadata, domain = "adsl"),
    regexp = "Domain 'adsl' matched 2 rows in the 'dataset' column of the dataset metadata; expected exactly 1"
  )
})

## Test 5: xportr_df_label: error when domain is not supplied ----
test_that("df_label Test 5: xportr_df_label: error when domain is not supplied", {
  adsl <- minimal_table()
  metadata <- data.frame(dataset = "adsl", label = "Subject-Level Analysis")

  expect_error(
    xportr_df_label(adsl, metadata),
    regexp = "`domain` must be supplied to assign a dataset label"
  )
})

## Test 6: xportr_write: error when domain case does not match metadata (#333) ----
test_that("df_label Test 6: xportr_write: error when domain case does not match metadata", {
  skip_if_not_installed("withr")
  adsl <- minimal_table()
  metadata <- data.frame(dataset = "ADSL", label = "Subject-Level Analysis")

  expect_error(
    xportr_write(adsl, withr::local_file("adsl.xpt"), metadata = metadata, domain = "adsl"),
    regexp = "Domain 'adsl' was not found"
  )
})
