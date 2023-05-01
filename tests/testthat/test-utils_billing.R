test_that("required fields in 'etm' table exist", {
  fields <- c("EMPLOYEENAME", "HOURS", "DST_ACCT_UNIT", "DST_ACCT_UNIT_NM", "ACTIVITY",
              "DESCRIPTION", "FY", "PAYPRD", "TR_DATE")
  for (f in fields) {
    expect_true( !!f %in% (etm %>% colnames()))
  }
  
})
