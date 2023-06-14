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

test_that("getPIList() returns a data frame", {
  expect_s3_class(getPIList(), "data.frame")
})


test_that("getUtilization() returns the correct info when filtering by project", {
  testset <- readRDS(test_path("fixtures", "utilization.rds"))
  expect_equal(getUtilization(start='2022-06-20', end='2022-07-20', 
                              projectcode=RSC, 
                              groups='queue'), 
               testset)
})

test_that("getUtilization() returns the correct info when filtering by user", {
  testset <- readRDS(test_path("fixtures", "utilization_user.rds"))
  expect_equal(getUtilization(start='2022-06-20', end='2022-07-20', 
                              usercode=staylo, 
                              groups='project_name'), 
               testset)
})


test_that("getUserUtilization() returns the correct info", {
  testset <- readRDS(test_path("fixtures", "userUtilization.rds"))
  expect_equal(getUserUtilization(start='2022-06-20', end='2022-07-20', 
                                  usercode=staylo, 
                                  projectcode=RSC), 
               testset)
  
})

test_that("getActiveUsers() returns the correct info", {
  testset <- readRDS(test_path("fixtures", "activeUsers.rds"))
  expect_equal(getActiveUsers(start="2022-06-20", end="2022-07-20"), 
               testset)
})

test_that("getQueueUtilization() returns the correct info", {
  testset <- readRDS(test_path("fixtures", "queueUtilization.rds"))
  expect_equal(getQueueUtilization(start="2022-06-20", end="2022-07-20", 
                                   usercode=staylo, 
                                   projectcode=RSC), 
               testset)
})

test_that("getProjectUtilization() returns the correct info when filtering on user", {
  testset <- readRDS(test_path("fixtures", "projectUtilizationUser.rds"))
  expect_equal(getProjectUtilization(start='2022-06-20', end='2022-07-20',
                                     usercode=staylo), 
               testset)
})

test_that("getProjectUtilization() returns the correct info when filtering on a project list", {
  testset <- readRDS(test_path("fixtures", "projectUtilizationProj.rds"))
  projectcode <- c('207f23bf-acb6-4835-8bfe-142436acb58c', '9164fb2f-42f9-4075-a1f9-e5e52f22fcfc')
  expect_equal(getProjectUtilization(start='2022-06-20', end='2022-07-20',
                                     projectcode=projectcode), 
               testset)
})

test_that("getDeptUtilization() returns the correct info", {
  testset <- readRDS(test_path("fixtures", "deptUtilization.rds"))
  expect_equal(getDeptUtilization(start='2022-06-20', end='2022-07-20'), 
               testset)
})

test_that("getLanInfo() returns a table with the correct fields", {
  testset <- readRDS(test_path("fixtures", "lanInfo.rds"))
  expect_equal(colnames(getLanInfo(projectcode = RSC)),
               colnames(testset))
})

test_that("getProjectInfo() returns a table with the correct fields", {
  testset <- readRDS(test_path("fixtures", "projInfo.rds"))
  expect_equal(colnames(getProjectInfo(projectcode = RSC)),
               colnames(testset))
})

test_that("getProjectUsers() returns a table with the correct fields", {
  testset <- readRDS(test_path("fixtures", "projUsers.rds"))
  expect_equal(colnames(getProjectUsers(projectcode = RSC)),
               colnames(testset))
})

test_that("getProjectLanInfo() returns a table with the correct fields", {
  testset <- readRDS(test_path("fixtures", "projLanInfo.rds"))
  expect_equal(colnames(getProjectLanInfo(usercode = staylo)),
               colnames(testset))
})

test_that("getUserInfo() returns a table with the correct fields", {
  testset <- readRDS(test_path("fixtures", "userInfo.rds"))
  expect_equal(colnames(getUserInfo(usercode = staylo)),
               colnames(testset))
})

test_that("getDeptProjects() returns a table with the correct fields", {
  testset <- readRDS(test_path("fixtures", "deptProjects.rds"))
  dept <- "Global Infectious Disease"
  expect_equal(colnames(getDeptProjects(dept = dept, start='2022-06-20', end='2022-07-20')),
               colnames(testset))
})

test_that("getPIProjects() returns a table with the correct fields", {
  testset <- readRDS(test_path("fixtures", "piProjects.rds"))
  investigator <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
  expect_equal(colnames(getPIProjects(user = investigator, 
                                      start='2022-06-20', 
                                      end='2022-07-20')),
               colnames(testset))
})

