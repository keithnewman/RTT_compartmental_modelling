
<!-- README.md is generated from README.Rmd. Please edit that file -->

# RTTshiny

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/nhs-bnssg-analytics/RTT_compartmental_modelling/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/nhs-bnssg-analytics/RTT_compartmental_modelling/actions/workflows/R-CMD-check.yaml)
[![codecov](https://codecov.io/gh/nhs-bnssg-analytics/RTT_compartmental_modelling/graph/badge.svg?token=O2KBKLVUOD)](https://codecov.io/gh/nhs-bnssg-analytics/RTT_compartmental_modelling)
<!-- badges: end -->

The goal of RTTshiny is to provide an interface to a stock-and-flow
model on NHS Referral to Treatment data, to allow planners to understand
how changes in future treatment capacity can effect the waiting list
size and knock on performance.

## Run without installing

If you have R installed on your machine, the following command may work
to run the application without installing the package:

``` r
# install.packages("shiny")
shiny::runGitHub("RTT_compartmental_modelling", "nhs-bnssg-analytics")
```

## Installation

You can install the development version of RTTshiny from
[GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github(
  "nhs-bnssg-analytics/RTT_compartmental_modelling",
  dependencies = "Suggests"
)
```

## Usage

To launch the Shiny app following installation:

``` r
RTTshiny::run_app()
```

## Data preparation pipeline

The package includes a [targets](https://docs.ropensci.org/targets/)
pipeline that downloads the published RTT data and prepares it in the
form used by the app: the latest month and the 24 months before it
(`rtt_24months`), and a smaller version covering the latest month and
the 12 before it, limited to the providers in the latest RTT file
(`rtt_12months`).

Running the pipeline only saves these tables on your machine. The app
reads its data from separately published pins, so running the pipeline
does not change what the app shows.

### Running the pipeline

The pipeline needs the `targets` package, and an internet
connection to download the data:

``` r
install.packages("targets")
```

Then, with RTTshiny installed, run:

``` r
RTTshiny::run_rtt_pipeline()
```

The results are saved in a “data store”, which is the `_targets` folder
in your working directory unless you choose another with the `store`
argument. The first run downloads every month of data, so it takes much
longer than later runs. After that, running the pipeline again with the
same store checks for newly published data and only downloads months
that it does not already have.

### Using the results

Load the outputs from the data store with `targets::tar_read()`:

``` r
rtt_24months <- targets::tar_read(rtt_24months)
rtt_12months <- targets::tar_read(rtt_12months)
```

If you chose a different folder for the data store, give it here too,
for example `targets::tar_read(rtt_24months, store = "path/to/store")`.

### Changing the pipeline

The pipeline is defined in [`inst/_targets.R`](inst/_targets.R) and its
functions are in [`R/utils_pipeline.R`](R/utils_pipeline.R). It runs
using the installed version of RTTshiny, so after changing either file,
re-install the package (for example with `devtools::install()`) before
running the pipeline again.

## Web pages

See more information about the model on the [pkgdown
website](https://nhs-bnssg-analytics.github.io/RTT_compartmental_modelling/).
