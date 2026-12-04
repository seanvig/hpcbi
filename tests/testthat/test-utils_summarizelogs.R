# test_that("summarizing by different fields returns consistent usage", {
#   start <- '2020-07-20'
#   end <- '2020-08-20'
#   user <- summarizeLogs(start, end, groups="User", showQuery = FALSE)
#   proj <- summarizeLogs(start, end, groups="Project", showQuery = FALSE)
#   pi <- summarizeLogs(start, end, groups="PI", showQuery = FALSE)
#   dept <- summarizeLogs(start, end, groups="Department", showQuery = FALSE)
#   queue <- summarizeLogs(start, end, groups="Queue", showQuery = FALSE)
#   tier <- summarizeLogs(start, end, groups="Tier", showQuery = FALSE)
#   testfun <-function(x){x %>% ungroup() %>% summarize(sum(Usage, na.rm=TRUE)) %>% pull()}
#   expect_equal(testfun(proj), testfun(user))
#   expect_equal(testfun(pi), testfun(user))
#   expect_equal(testfun(dept), testfun(user))
#   expect_equal(testfun(queue), testfun(user))
#   expect_equal(testfun(tier), testfun(user))
# })

test_that("getUsage() returns the correct info when grouping by queue", {
  testset <- readRDS(test_path("fixtures", "getUsage_Queue.rds"))
  data <- getUsage(start='2022-06-20', end='2022-06-21', 
                   groups='Queue') %>%
    arrange(rundate, Queue)
  expect_s3_class(data, "tbl_df")
  expect_equal(data, testset)
})

test_that("getUsage() produces message when incorrect group value passed", {
  # logs <- readRDS(test_path("fixtures", "annotateLogs.rds"))
  expect_message(getUsage(start='2022-06-20', end='2022-06-21', groups='foo'))
})


test_that("summarizeUsage() returns the correct info when grouping by user", {
  testset <- readRDS(test_path("fixtures", "summarizeUsage_User.rds"))
  # logs <- readRDS(test_path("fixtures", "annotateLogs.rds"))
  data <- summarizeUsage(start='2022-06-20', end='2022-06-21',
                         groups="User")
  expect_equal(data, testset)
})

test_that("summarizeUsage() returns the correct info when grouping by Department", {
  testset <- readRDS(test_path("fixtures", "summarizeUsage_Dept.rds"))
  # logs <- annotateLogs(start=core_date, end=core_date %m+% months(1))
  data <- summarizeUsage(start=core_date, end=core_date %m+% months(1),
                         groups="Department")
  expect_equal(data, testset)
})

test_that("summarizeUsage() returns the correct info when filtering on a list of projects", {
  testset <- readRDS(test_path("fixtures", "summarizeUsage_Proj.rds"))
  data <- summarizeUsage(start='2022-06-20', end='2022-07-20',
                         projectcode=RSC,
                         groups="Project")
  expect_equal(data, testset)
})

test_that("Billing interval returns a tbl_df with Cost and Queue columns", {
  data <- summarizeUsage(start='2022-01-01', end='2023-01-01', projectcode=RSC, interval="Billing", groups="Queue")
  expect_s3_class(data, "tbl_df")
  expect_true(all(c("Queue", "Usage", "Cost") %in% colnames(data)))
  expect_type(data$Cost, "character")
})

test_that("Billing interval handles December month-boundary correctly", {
  data <- getUsage(start='2022-11-01', end='2023-02-01', projectcode=RSC, interval="Billing", groups="Queue")
  expect_s3_class(data, "tbl_df")
  if (nrow(data) > 0) {
    expect_false(any(is.na(data$rundate)))
  }
})
