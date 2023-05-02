test_that("required fields in 'etm' table exist", {
  fields <- c("EMPLOYEENAME", "HOURS", "DST_ACCT_UNIT", "DST_ACCT_UNIT_NM", "ACTIVITY",
              "DESCRIPTION", "FY", "PAYPRD", "TR_DATE")
  for (f in fields) {
    expect_true( !!f %in% (etm %>% colnames()))
  }
  
})

test_that("getFTECharges() returns the correct info", {
  testset <- readRDS(test_path("fixtures", "fteCharges.rds"))
  expect_equal(getFTECharges(start='2023-01-20', end='2023-02-20'), 
               testset)
})

test_that("getHourlyCharges() returns the correct info", {
  testset <- readRDS(test_path("fixtures", "hourlyCharges.rds"))
  expect_equal(getHourlyCharges(start='2023-01-20', end='2023-02-20'), 
               testset)
})


