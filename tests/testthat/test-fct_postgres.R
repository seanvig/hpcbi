test_that("hpc_registration db connection is valid", {
  expect_true(db$valid)
})

test_that("hpc_registration tables exist", {
  tables <- c("hpc_log", "project", "users", "project_lan", "project_user", "lan")
  for (t in tables) {
    expect_true(!!t %in% DBI::dbListTables(db))
  }
})

