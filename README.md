
<!-- README.md is generated from README.Rmd. Please edit that file -->

# hpcbi

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)

[![Launch App](https://shields.io)](https://your-live-app-url-here)


<!-- badges: end -->

The goal of hpcbi is to provide an interactive business intelligence
dashboard to provide information about HPC utilization metrics and
telemetry.

## Development

This shiny dashboard was built using the `golem` framework. Details on
how to use `golem` for development and maintenance can be found at
<https://engineering-shiny.org/index.html>.

`golem` provides a set of tools and templates for building and deploying
shiny applications. Shiny apps are built using a package framework. The
app could potentially be built as a full package, but it does not have
to. Nonetheless, this framework allows you take advantage of the
conveniences of packages such as `devtools`, `usethis`, `testthat`, etc.
`golem` also provides templates for the shiny app and utilities for
deploying the app under a variety of scenarios, including shiny server,
rstudioconnect, and shinyappsio. This is the approach recommended by the
development team at RStudio.

To follow the development and deployment template, you can follow the
steps outlined in the .R files found in `dev/` directory.

## Installation

To deploy a shiny app to the shiny server, there needs to be an
appropriate `app.R` file placed into the the relevant directory inside
`~/ShinyApps/`. This is easily done by cloning this repo into that
directory under the desired account. For example
`/home/svc_rsc_hpc_log/ShinyApps/hpcbi`. This would then deploy the app
with the following url:  
<https://research-shiny/svc_rsc_hpc_log/hpcbi/>

## Using `README.Rmd`

What is special about using `README.Rmd` instead of just `README.md`?
You can include R chunks like so:

``` r
summary(cars)
#>      speed           dist       
#>  Min.   : 4.0   Min.   :  2.00  
#>  1st Qu.:12.0   1st Qu.: 26.00  
#>  Median :15.0   Median : 36.00  
#>  Mean   :15.4   Mean   : 42.98  
#>  3rd Qu.:19.0   3rd Qu.: 56.00  
#>  Max.   :25.0   Max.   :120.00
```

You’ll still need to render `README.Rmd` regularly, to keep `README.md`
up-to-date. `devtools::build_readme()` is handy for this. You could also
use GitHub Actions to re-render `README.Rmd` every time you push. An
example workflow can be found here:
<https://github.com/r-lib/actions/tree/v1/examples>.

You can also embed plots, for example:

<img src="man/figures/README-pressure-1.png" width="100%" />

In that case, don’t forget to commit and push the resulting figure
files, so they display on GitHub and CRAN.
