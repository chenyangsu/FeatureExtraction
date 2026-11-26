# This file covers the code in GetCovariatesFromCohortAttributes.R.
# NOTE: Functionality is described in detail in the following vignette:
# http://ohdsi.github.io/FeatureExtraction/articles/CreatingCovariatesUsingCohortAttributes.html
#
# View coverage for this file using
# library(testthat); library(FeatureExtraction)
# covr::file_report(covr::file_coverage("R/GetCovariatesFromCohortAttributes.R", "tests/testthat/test-GetCovariatesFromCohortAttributes.R"))

test_that("getDbCohortAttrCovariatesData aggregation not supported check", {
  skip_if_not(dbms == "sqlite" && exists("eunomiaConnection"))
  expect_error(getDbCohortAttrCovariatesData(
    connection = eunomiaConnection,
    cdmDatabaseSchema = eunomiaCdmDatabaseSchema,
    covariateSettings = createDefaultCovariateSettings(),
    aggregated = TRUE
  ))
})

test_that("getDbCohortAttrCovariatesData CDM v4 not supported check", {
  skip_if_not(dbms == "sqlite" && exists("eunomiaConnection"))
  expect_error(getDbCohortAttrCovariatesData(
    connection = eunomiaConnection,
    cdmDatabaseSchema = eunomiaCdmDatabaseSchema,
    cdmVersion = "4",
    covariateSettings = createDefaultCovariateSettings()
  ))
})

test_that("getDbCohortAttrCovariatesData hasIncludedAttributes == 0", {
  skip_on_cran()
  # TODO: This test is probably good to run on all DB platforms
  skip_if_not(dbms == "sqlite" && exists("eunomiaConnection"))
  covariateSettings <- createCohortAttrCovariateSettings(
    attrDatabaseSchema = eunomiaOhdsiDatabaseSchema,
    cohortAttrTable = cohortAttributeTable,
    attrDefinitionTable = attributeDefinitionTable,
    includeAttrIds = c(),
    isBinary = FALSE,
    missingMeansZero = FALSE
  )
  result <- getDbCohortAttrCovariatesData(
    connection = eunomiaConnection,
    cdmDatabaseSchema = eunomiaCdmDatabaseSchema,
    cohortTable = cohortTable,
    covariateSettings = covariateSettings
  )
  expect_equal(class(result), "CovariateData")
})

test_that("getDbCohortAttrCovariatesData hasIncludedAttributes > 0", {
  skip_on_cran()
  # TODO: This test is probably good to run on all DB platforms
  skip_if_not(dbms == "sqlite" && exists("eunomiaConnection"))
  covariateSettings <- createCohortAttrCovariateSettings(
    attrDatabaseSchema = eunomiaOhdsiDatabaseSchema,
    cohortAttrTable = cohortAttributeTable,
    attrDefinitionTable = attributeDefinitionTable,
    includeAttrIds = c(1),
    isBinary = FALSE,
    missingMeansZero = TRUE
  )
  result <- getDbCohortAttrCovariatesData(
    connection = eunomiaConnection,
    cdmDatabaseSchema = eunomiaCdmDatabaseSchema,
    cohortTable = cohortTable,
    covariateSettings = covariateSettings,
    cohortIds = c(1, 2)
  )
  expect_equal(class(result), "CovariateData")
})

test_that("createCohortAttrCovariateSettings check", {
  skip_if_not(dbms == "sqlite" && exists("eunomiaConnection"))
  result <- createCohortAttrCovariateSettings(attrDatabaseSchema = "main")
  expect_equal(class(result), "covariateSettings")
})

test_that("getDbCohortAttrCovariatesData cohortId warning", {
  skip_on_cran()
  skip_if_not(dbms == "sqlite" && exists("eunomiaConnection"))
  covariateSettings <- createCohortAttrCovariateSettings(
    attrDatabaseSchema = eunomiaOhdsiDatabaseSchema,
    cohortAttrTable = cohortAttributeTable,
    attrDefinitionTable = attributeDefinitionTable,
    includeAttrIds = c(1),
    isBinary = FALSE,
    missingMeansZero = TRUE
  )
  # cohortId argument
  expect_warning(getDbCohortAttrCovariatesData(
    connection = eunomiaConnection,
    cdmDatabaseSchema = eunomiaCdmDatabaseSchema,
    cohortTable = cohortTable,
    covariateSettings = covariateSettings,
    cohortId = 1
  ), "cohortId argument has been deprecated, please use cohortIds")
})

test_that("getDbCohortAttrCovariatesData joins on cohort_start_date for repeated subjects", {
  connDetails <- DatabaseConnector::createConnectionDetails(dbms = "sqlite", server = ":memory:")
  conn <- DatabaseConnector::connect(connDetails)
  withr::defer(DatabaseConnector::disconnect(conn))

  cohort <- data.frame(
    cohort_definition_id = c(1L, 1L),
    subject_id = c(10L, 10L),
    cohort_start_date = as.Date(c("2020-01-01", "2020-06-01")),
    cohort_end_date = as.Date(c("2020-02-01", "2020-07-01")),
    row_id = c(1L, 2L)
  )
  cohortAttr <- data.frame(
    cohort_definition_id = c(1L, 1L),
    subject_id = c(10L, 10L),
    cohort_start_date = as.Date(c("2020-01-01", "2020-06-01")),
    attribute_definition_id = c(1L, 1L),
    value_as_number = c(100, 200)
  )
  attrDef <- data.frame(attribute_definition_id = 1L, attribute_name = "Score")

  DatabaseConnector::insertTable(connection = conn, tableName = "cohort", data = cohort, createTable = TRUE)
  DatabaseConnector::insertTable(connection = conn, tableName = "cohort_attribute", data = cohortAttr, createTable = TRUE)
  DatabaseConnector::insertTable(connection = conn, tableName = "attribute_definition", data = attrDef, createTable = TRUE)

  covariateSettings <- createCohortAttrCovariateSettings(
    analysisId = 1,
    attrDatabaseSchema = "main",
    attrDefinitionTable = "attribute_definition",
    cohortAttrTable = "cohort_attribute",
    includeAttrIds = c(1)
  )
  result <- getDbCohortAttrCovariatesData(
    connection = conn,
    cdmDatabaseSchema = "main",
    cohortTable = "cohort",
    cohortIds = 1,
    rowIdField = "row_id",
    covariateSettings = covariateSettings
  )
  covs <- collect(result$covariates)
  covs <- covs[order(covs$rowId), ]
  expect_equal(nrow(covs), 2)
  expect_equal(covs$rowId, c(1, 2))
  expect_equal(covs$covariateValue, c(100, 200))
})
