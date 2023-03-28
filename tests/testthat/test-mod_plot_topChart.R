testServer(
  mod_plot_topChart_server,
  # Add here your module params
  args = list(df = reactive({readRDS(test_path("fixtures", "userUtilization.rds"))}),
              cols=reactive({c("User", "Utilization", "user_email", "user_name", "Cost")}),
              line.color = "#7CAE00", point.color = "#00BE67",
              tooltip = c("label", "label2", "label3", "Utilization")
              ),
  {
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
    expect_is(data(), "tbl")
    
})

## Test that null df returns an error
testServer(
  mod_plot_topChart_server,
  # Add here your module params
  args = list(df = reactive({NULL}),
              cols=reactive({NULL}),
              line.color = "#7CAE00", point.color = "#00BE67",
              tooltip = c("label")
  ),
  {
    expect_error(data())
    
  })

 

test_that("module ui works", {
  ui <- mod_plot_topChart_output(id = "test")
  golem::expect_shinytaglist(ui)
  # Check that formals have not been removed
  fmls <- formals(mod_plot_topChart_output)
  for (i in c("id")){
    expect_true(i %in% names(fmls))
  }
})
 
