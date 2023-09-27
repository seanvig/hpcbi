test_that("getJobLogs() returns a tbl with the correct data fields", {
  testset <- readRDS(test_path("fixtures", "jobLogs.rds"))
  data <- getJobLogs(start='2022-06-20', end='2022-07-20', usercode=staylo, projectcode=RSC)
  expect_s3_class(data, "tbl")
  expect_equal(colnames(data), colnames(testset))
})

test_that("getMemoryUsage() returns a tbl with the correct data fields", {
  testset <- readRDS(test_path("fixtures", "memoryUsage.rds"))
  data <- getMemoryUsage(start='2022-06-20', end='2022-07-20', usercode=staylo)
  expect_equal(colnames(data), colnames(testset))
  expect_s3_class(data, "tbl")
})

test_that("getCpuUsage() returns a tbl with the correct data fields", {
  testset <- readRDS(test_path("fixtures", "cpuUsage.rds"))
  data <- getCpuUsage(start='2022-06-20', end='2022-07-20', usercode=staylo)
  expect_s3_class(data, "tbl")
  expect_equal(colnames(data), colnames(testset))
})

test_that("getTimeUsage() returns a tbl with the correct data fields", {
  testset <- readRDS(test_path("fixtures", "timeUsage.rds"))
  data <- getTimeUsage(start='2022-06-20', end='2022-07-20', usercode=staylo)
  expect_s3_class(data, "tbl")
  expect_equal(colnames(data), colnames(testset))
})
