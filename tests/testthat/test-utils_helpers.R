test_that("required fields in 'users' table exist", {
  fields <- c("user_code", "department", "user_email", "username")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "users"))
  }
})


test_that("required fields in 'project' table exist", {
  fields <- c("project_code", "project_name")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "project"))
  }
})

test_that("required fields in 'hpc_log' table exist", {
  fields <- c("start_datetm", "end_datetm", "queue", "event_jobid", "ncpus", 
              "duration_min", "units", "project_code", "user_name")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "hpc_log"))
  }
})

test_that("required fields in 'project_lan' table exist", {
  fields <- c("project_code", "effective_start_date", "effective_end_date")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "project_lan"))
  }
})


test_that("required fields in 'lan' table exist", {
  fields <- c("lan_code", "owner_email", "pi_email_or_group_id", "accounting_unit",
              "expiration_date")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "lan"))
  }
})

test_that("getTotalUsers returns a number", {
  expect_vector(getTotalUsers(), ptype=double(), size=1)
})

test_that("getTotalProjects returns a number", {
  expect_vector(getTotalProjects(), ptype = double(), size=1)
})

test_that("getTotalDepts returns a number", {
  expect_vector(getTotalDepts(), ptype = integer(), size=1)
})

test_that("getProjectList returns a character vector", {
  expect_vector(getProjectList(), ptype = character())
})

