test_that("required fields in 'users' table exist", {
  fields <- c("user_code", "department", "user_email", "username", "job_title")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "users"))
  }
})

test_that("required fields in 'project' table exist", {
  fields <- c("project_code", "project_name", 
              "project_created_datetm", "project_updated_datetm")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "project"))
  }
})

test_that("required fields in 'hpc_log' table exist", {
  fields <- c("start_datetm", "end_datetm", "queue", "event_jobid", 
              "duration_min", "units", "project_code", "user_name",
              "memory_gb", "peak_memory_gb", "avg_memory_gb",
              "ncpus", "ngpus", "peak_cpu_pct", "queue_datetm", "account")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "hpc_log"))
  }
})

test_that("required fields in 'project_lan' table exist", {
  fields <- c("project_code", "lan_code", "effective_start_date", "effective_end_date")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "project_lan"))
  }
})

test_that("required fields in 'project_user' table exist", {
  fields <- c("project_code", "user_code", "expiration_date", "create_datetm")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "project_user"))
  }
})

test_that("required fields in 'lan' table exist", {
  fields <- c("lan_code", "owner_email", "pi_email_or_group_id", "accounting_unit",
              "expiration_date", "lan")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "lan"))
  }
})

test_that("getTotalUsers() returns a number", {
  expect_vector(getTotalUsers(), ptype=double(), size=1)
})

test_that("getTotalProjects() returns a number", {
  expect_vector(getTotalProjects(), ptype = double(), size=1)
})

test_that("getTotalDepts() returns a number", {
  expect_vector(getTotalDepts(), ptype = integer(), size=1)
})

test_that("getProjectList() returns a character vector", {
  expect_vector(getProjectList(), ptype = character())
})

test_that("getUserList() returns a character vector", {
  expect_vector(getUserList(), ptype = character())
})

test_that("getDeptList() returns a character vector", {
  expect_vector(getDeptList(), ptype = character())
})

test_that("projectFilter() returns a tbl_lazy with the correct data fields", {
  testset <- readRDS(test_path("fixtures", "projectFilter.rds"))
  data1 <- projectFilter(picode=staylo)
  data2 <- projectFilter(projectcode=RSC)
  data3 <- projectFilter(lancode=RSClan)
  data4 <- projectFilter(departmentcode="Research Scientific Computing")
  
  expect_s3_class(data1, "tbl_lazy")
  expect_equal(colnames(data1), colnames(testset))
  expect_s3_class(data2, "tbl_lazy")
  expect_equal(colnames(data2), colnames(testset))
  expect_s3_class(data3, "tbl_lazy")
  expect_equal(colnames(data3), colnames(testset))
  expect_s3_class(data4, "tbl_lazy")
  expect_equal(colnames(data4), colnames(testset))
})

test_that("userFilter() returns a tb_lazy with the correct data fields", {
  testset <- readRDS(test_path("fixtures", "userFilter.rds"))
  data1 <- userFilter(start="2022-06-20", end="2022-07-20", projectcode=RSC)
  data2 <- userFilter(start="2022-06-20", end="2022-07-20", usercode=staylo)
  expect_s3_class(data1, "tbl_lazy")
  expect_equal(colnames(data1), colnames(testset))
  expect_s3_class(data2, "tbl_lazy")
  expect_equal(colnames(data2), colnames(testset))
})

test_that("filterLogs() returns a tbl_lazy with the correct data fields", {
  testset <- readRDS(test_path("fixtures", "filterLogs.rds"))
  data <- filterLogs(start='2022-06-20', end='2022-07-20', projectcode=RSC)
  expect_s3_class(data, "tbl_lazy")
  expect_equal(colnames(data), colnames(testset))
})

test_that("annotateLogs() returns a tbl_lazy with the correct data fields", {
  testset <- readRDS(test_path("fixtures", "annotateLogs.rds"))
  data <- annotateLogs(start='2022-06-20', end='2022-06-21')
  expect_s3_class(data, "tbl_lazy")
  expect_equal(colnames(data), colnames(testset))
})

test_that("getUsage() returns the correct info when grouping by queue", {
  testset <- readRDS(test_path("fixtures", "getUsage_Queue.rds"))
  logs <- readRDS(test_path("fixtures", "annotateLogs.rds"))
  data <- getUsage(logs=logs, 
                   groups='Queue')
  expect_s3_class(data, "tbl_df")
  expect_equal(data, testset)
})

test_that("getUsage() produces message when incorrect group value passed", {
  logs <- readRDS(test_path("fixtures", "annotateLogs.rds"))
  expect_message(getUsage(logs=logs, groups='foo'))
})


test_that("summarizeUsage() returns the correct info when grouping by user", {
  testset <- readRDS(test_path("fixtures", "summarizeUsage_User.rds"))
  logs <- readRDS(test_path("fixtures", "annotateLogs.rds"))
  data <- summarizeUsage(logs=logs,
                         groups="User")
  expect_equal(data, testset)
})

test_that("summarizeUsage() returns the correct info when grouping by Department", {
  testset <- readRDS(test_path("fixtures", "summarizeUsage_Dept.rds"))
  logs <- annotateLogs(start=core_date, end=core_date %m+% months(1))
  data <- summarizeUsage(logs=logs,
                         groups="Department")
  expect_equal(data, testset)
})

test_that("summarizeUsage() returns the correct info when filtering on a list of projects", {
  testset <- readRDS(test_path("fixtures", "summarizeUsage_Proj.rds"))
  projectcode <- c('207f23bf-acb6-4835-8bfe-142436acb58c', '9164fb2f-42f9-4075-a1f9-e5e52f22fcfc')
  logs <- annotateLogs(start='2022-06-20', end='2022-07-20',
                       projectcode=projectcode)
  data <- summarizeUsage(logs=logs,
                         groups="Project")
  expect_equal(data, testset)
})

test_that("A standard project bill is processed correctly", {
  logs <- annotateLogs(start='2023-07-20', end='2023-08-20', projectcode=RSC, interval="Billing")
  data <- summarizeUsage(logs, groups = "Queue")
  expect_equal(data$Cost[data$Queue=="paidq"], mycurrency(55.28))
})

test_that("A project with multiple LANs is process correctly near the boundary", {
  hiv <- "9e1e1ca0-127c-4d1c-b021-aeedac3115cb"
  logs <- annotateLogs(start='2023-07-20', end='2023-08-20', projectcode=hiv, interval="Billing")
  data <- summarizeUsage(logs, groups = "Queue")
  expect_equal(data$Cost[data$Queue=="paidq"], mycurrency(436.26))
})

test_that("getActiveUsers() returns the correct info", {
  testset <- readRDS(test_path("fixtures", "activeUsers.rds"))
  expect_equal(getActiveUsers(start="2022-06-20", end="2022-07-20"), 
               testset)
})

test_that("getProjectLanInfo() returns a table with the correct fields", {
  testset <- readRDS(test_path("fixtures", "projLanInfo.rds"))
  data <- getProjectLanInfo(projectcode = RSC)
  expect_equal(colnames(data), colnames(testset))
})

test_that("getUserInfo() returns a table with the correct fields", {
  testset <- readRDS(test_path("fixtures", "userInfo.rds"))
  data <- getUserInfo(usercode = staylo)
  expect_equal(colnames(data), colnames(testset))
})

test_that("selectChoices() returns an error if x is not a valid column name", {
  expect_error(selectChoices("foo"))
})

test_that("parseEmail correctly parses email addresses",{
  expect_equal(parseEmail("sean.taylor@seattlechildrens.org"), "Taylor, Sean")
})

test_that("parseInfo returns HTML", {
  data <- parseInfo(tabname = "User", usercode=staylo)
  expect_s3_class(data, "html")
})

