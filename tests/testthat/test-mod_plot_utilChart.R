testServer(
  mod_plot_utilChart_server,
  # Add here your module params
  args = list(df = reactive(readRDS(test_path("tests/testthat/fixtures/getUsage_Queue.rds"))), groups=reactive("Queue"))
  , {
    ns <- session$ns
    expect_true(
      inherits(ns, "function")
    )
    expect_true(
      grepl(id, ns(""))
    )
    expect_true(
      grepl("test", ns("test"))
    )
})


test_that("module ui works", {
  ui <- mod_plot_utilChart_output(id = "test")
  golem::expect_shinytaglist(ui)
  # Check that formals have not been removed
  fmls <- formals(mod_plot_utilChart_output)
  for (i in c("id")){
    expect_true(i %in% names(fmls))
  }
})
 
