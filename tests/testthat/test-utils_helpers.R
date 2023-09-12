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
  fields <- c("project_code", "lan_code", "effective_start_date", "effective_end_date")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "project_lan"))
  }
})

test_that("required fields in 'project_user' table exist", {
  fields <- c("project_code", "user_code")
  for (f in fields) {
    expect_true( !!f %in% DBI::dbListFields(db, "project_user"))
  }
})

test_that("required fields in 'lan' table exist", {
  fields <- c("lan_code", "owner_email", "pi_email_or_group_id", "accounting_unit",
              "expiration_date")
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

test_that("getUsage() returns the correct info when filtering by project", {
  testset <- readRDS(test_path("fixtures", "usage.rds"))
  # data <- getUsage(start='2022-06-20', end='2022-07-20', 
  #                  projectcode=RSC, 
  #                  groups='queue')
  data <- getUsage(start='2022-06-20', end='2022-07-20', 
                   projectcode=RSC, 
                   groups='Queue')
  
  expect_equal(data, testset)
})

test_that("getUsage() returns the correct info when filtering by user", {
  testset <- readRDS(test_path("fixtures", "usage_user.rds"))
  # data <- getUsage(start='2022-06-20', end='2022-07-20', 
  #                  usercode=staylo, 
  #                  groups='project_name')
  data <- getUsage(start='2022-06-20', end='2022-07-20', 
                   usercode=staylo, 
                   groups='Project')
  expect_equal(data, testset)
})


test_that("getUserUsage() returns the correct info", {
  testset <- readRDS(test_path("fixtures", "userUsage.rds"))
  data <- summarizeUsage(start='2022-06-20', end='2022-07-20',
                         usercode=staylo, projectcode=RSC,
                         groups="User")
  # data <- getUserUsage(start='2022-06-20', end='2022-07-20', 
  #                      usercode=staylo, 
  #                      projectcode=RSC)
  expect_equal(data, testset)
})

test_that("getActiveUsers() returns the correct info", {
  testset <- readRDS(test_path("fixtures", "activeUsers.rds"))
  expect_equal(getActiveUsers(start="2022-06-20", end="2022-07-20"), 
               testset)
})

test_that("getQueueUsage() returns the correct info", {
  testset <- readRDS(test_path("fixtures", "queueUsage.rds"))
  data <- summarizeUsage(start='2022-06-20', end='2022-07-20',
                         usercode=staylo, projectcode=RSC,
                         groups="Queue")
  # data <- getQueueUsage(start="2022-06-20", end="2022-07-20", 
  #                       usercode=staylo, 
  #                       projectcode=RSC)
  expect_equal(data, testset)
})

test_that("getProjectUsage() returns the correct info when filtering on user", {
  testset <- readRDS(test_path("fixtures", "projectUsageUser.rds"))
  data <- summarizeUsage(start='2022-06-20', end='2022-07-20',
                         usercode=staylo,
                         groups="Project")
  
  # data <- getProjectUsage(start='2022-06-20', end='2022-07-20',
  #                         usercode=staylo)
  expect_equal(data, testset)
})

test_that("getProjectUsage() returns the correct info when filtering on a project list", {
  testset <- readRDS(test_path("fixtures", "projectUsageProj.rds"))
  projectcode <- c('207f23bf-acb6-4835-8bfe-142436acb58c', '9164fb2f-42f9-4075-a1f9-e5e52f22fcfc')
  data <- summarizeUsage(start='2022-06-20', end='2022-07-20',
                         projectcode=projectcode,
                         groups="Project")
  
  # data <- getProjectUsage(start='2022-06-20', end='2022-07-20',
  #                         projectcode=projectcode)
  expect_equal(data, testset)
})

test_that("getDeptUsage() returns the correct info", {
  testset <- readRDS(test_path("fixtures", "deptUsage.rds"))
  data <- summarizeUsage(start='2022-06-20', end='2022-07-20',
                         groups="Department")
  # data <- getDeptUsage(start='2022-06-20', end='2022-07-20')
  expect_equal(data, testset)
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

test_that("projectFilter() returns a tbl with the correct data fields", {
  testset <- readRDS(test_path("fixtures", "projectFilter.rds"))
  data1 <- projectFilter(picode=staylo)
  data2 <- projectFilter(projectcode=RSC)
  data3 <- projectFilter(lancode=RSClan)
  data4 <- projectFilter(departmentcode="Research Scientific Computing")
  
  expect_s3_class(data1, "tbl")
  expect_equal(colnames(data1), colnames(testset))
  expect_s3_class(data2, "tbl")
  expect_equal(colnames(data2), colnames(testset))
  expect_s3_class(data3, "tbl")
  expect_equal(colnames(data3), colnames(testset))
  expect_s3_class(data4, "tbl")
  expect_equal(colnames(data4), colnames(testset))
})

test_that("projectFilter() returns a tbl with the correct data fields", {
  testset <- readRDS(test_path("fixtures", "userFilter.rds"))
  data1 <- userFilter(start="2022-06-20", end="2022-07-20", projectcode=RSC)
  data2 <- userFilter(start="2022-06-20", end="2022-07-20", usercode=staylo)
  expect_s3_class(data1, "tbl")
  expect_equal(colnames(data1), colnames(testset))
  expect_s3_class(data2, "tbl")
  expect_equal(colnames(data2), colnames(testset))
})

