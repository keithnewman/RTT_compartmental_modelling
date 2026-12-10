#' NHSRtt: A golem shiny app for modelling waiting times using a stock and flow method
#'
#'
#' @name RTTshiny
NULL

# data.table syntax is used within the package without importing data.table
.datatable.aware <- TRUE

utils::globalVariables(c(
  "trust",
  "specialty",
  ".",
  "period_id",
  "months_waited_id",
  ":=",
  "period",
  "type",
  "value",
  "months_waited",
  ".N",
  ".grid_order"
))
