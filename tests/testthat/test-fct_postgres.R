test_that("db connection is valid", {
  expect_true(DBI::dbIsValid(db))
})

test_that("required tables exist", {
  tables <- c("hpc_log", "project", "users", "project_lan", "project_user", "lan")
  for (t in tables) {
    expect_true(!!t %in% DBI::dbListTables(db))
  }
})

