# Pipeline for preparing the RTT data used by the app (the latest 25 months of
# data, and a smaller 13 month version)
#
# Run with RTTshiny::run_rtt_pipeline(). The functions used here are taken from
# the installed RTTshiny package (see R/utils_pipeline.R), so re-install it
# after changing them
#
# Memory use is kept low by downloading each month separately (a dynamic
# branch per month) and summing away the commissioner fields before the months
# are combined. Only months that are new since the last run are downloaded.

library(targets)

tar_option_set(
  # find the (internal) pipeline functions in the package, and re-run the
  # targets affected when they change
  envir = asNamespace("RTTshiny"),
  imports = "RTTshiny",
  # store targets as RDS files, matching the RDS pins the app reads. These can
  # be read directly with readRDS() (eg _targets/objects/rtt_24months)
  format = "rds",
  garbage_collection = 1 # free memory before every target
)

list(
  # check for newly published data every time the pipeline is run
  tar_target(
    latest_month,
    latest_rtt_month(),
    cue = tar_cue(mode = "always")
  ),
  tar_target(period_lkp, make_period_lkp(latest_month, n_months = 24)),
  tar_target(months, period_lkp$period),

  # one branch per month
  tar_target(
    rtt_month,
    download_rtt_month(months),
    pattern = map(months)
  ),
  tar_target(
    rtt_month_summary,
    summarise_rtt_month(rtt_month),
    pattern = map(rtt_month)
  ),

  # outputs (the monthly summaries are combined in month order)
  tar_target(rtt_24months, build_rtt_24months(rtt_month_summary, period_lkp)),
  tar_target(provider_lkp, get_provider_lkp(latest_month)),
  tar_target(
    rtt_12months,
    build_rtt_12months(rtt_24months, latest_month, provider_lkp)
  )
)
