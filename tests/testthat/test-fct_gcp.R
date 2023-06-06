test_that("L_BEAR_CUB tables exist", {
  tables <- c("BEAR_PAYROLL_DATA_NEW_20220906")
  for (t in tables) {
    expect_true(!!t %in% DBI::dbListTables(bearcub))
  }
})

test_that("L_BEAR_CUB is being updated", {
  latestdate <- etm %>%
    mutate(TR_DATE=date(TR_DATE)) %>% # convert string to date/time and extract the date
    select(TR_DATE) %>%
    arrange(desc(TR_DATE)) %>%
    head(n=1) %>%
    pull()
  currentinterval <- interval(today(), today()-weeks(3))
  
  expect_true(latestdate %within% currentinterval)
})

