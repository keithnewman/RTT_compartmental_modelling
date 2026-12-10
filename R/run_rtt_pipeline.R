#' Run the RTT data preparation pipeline
#'
#' Runs the targets pipeline that downloads the published RTT data and prepares
#' it in the form used by the app. Only the steps that are out of date are run,
#' so months that have already been downloaded into the data store are not
#' downloaded again.
#'
#' The targets package needs to be installed. The results are saved as RDS files.
#'
#' @param store path to the targets data store, where the results are saved. It
#'   is created if it doesn't exist
#'
#' @returns the path to the data store, invisibly. Load the results with, eg,
#'   `targets::tar_read(rtt_24months, store = store)`. The outputs are
#'   `rtt_24months` and `rtt_12months`
#'
#' @export
#'
#' @examples
#' \dontrun{
#' run_rtt_pipeline()
#' rtt_24months <- targets::tar_read(rtt_24months)
#' }
run_rtt_pipeline <- function(store = "_targets") {
  rlang::check_installed("targets")

  targets::tar_make(
    script = app_sys("_targets.R"),
    store = store
  )

  invisible(normalizePath(store))
}
