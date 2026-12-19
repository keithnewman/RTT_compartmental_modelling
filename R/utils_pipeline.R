# Functions used by the RTT data preparation pipeline (see inst/_targets.R)

# Dates ------------------------------------------------------------------------

#' The first day of the latest month of published RTT data
#' @noRd
latest_rtt_month <- function() {
  NHSRtt::latest_rtt_date() |>
    lubridate::floor_date(unit = "months")
}

#' Lookup of the months to collect (the latest month and the n_months before
#' it) and their period_id
#' @noRd
make_period_lkp <- function(latest_month, n_months = 24) {
  first_month <- lubridate::add_with_rollback(
    latest_month,
    lubridate::period(months = -n_months)
  )

  dplyr::tibble(
    period = seq(from = first_month, to = latest_month, by = "months"),
    period_id = seq_along(period)
  )
}

# Organisations ----------------------------------------------------------------

#' Lookup of the providers in the latest RTT file, as a named vector of
#' provider names, named with their provider codes
#'
#' latest_month isn't used, but passing it in means this is refreshed whenever
#' a new month of data is published
#' @noRd
get_provider_lkp <- function(latest_month) {
  NHSRtt::latest_orgs() |>
    dplyr::distinct(.data$`Provider Org Code`, .data$`Provider Org Name`) |>
    tibble::deframe()
}

# Monthly data -----------------------------------------------------------------

#' Download and tidy a single month of RTT data
#' @noRd
download_rtt_month <- function(month) {
  NHSRtt::get_rtt_data(date_start = month, date_end = month)
}

#' Summarise a single month of RTT data (summing away the commissioner fields,
#' pooling the months waited, and replacing the trust and specialty codes with
#' their names)
#'
#' This is the first half of RTTshiny:::aggregate_and_format_raw_data(). Every
#' group lies within a single month, so doing it a month at a time gives
#' identical results (to the bit), but means that only one month of the
#' (large) raw data needs to be held in memory at once
#' @noRd
summarise_rtt_month <- function(rtt_month) {
  summarise_raw_data(rtt_month)
}

# Outputs ----------------------------------------------------------------------

#' Pad the monthly summaries so that every combination is present (the second
#' half of RTTshiny:::aggregate_and_format_raw_data()), and add the
#' "Other - Total" specialty
#' @noRd
build_rtt_24months <- function(monthly_summaries, period_lkp) {
  rtt <- monthly_summaries |>
    pad_summarised_data(
      min_date = min(period_lkp$period),
      max_date = max(period_lkp$period),
      selected_specialties = unique(monthly_summaries$specialty)
    ) |>
    # replace period_id with the one from the lookup (equivalent to dropping
    # it and left joining the lookup, but without copying the whole table)
    dplyr::mutate(
      period_id = period_lkp$period_id[match(period, period_lkp$period)]
    )

  other_total <- rtt |>
    dplyr::filter(grepl("^Other -", specialty)) |>
    dplyr::summarise(
      value = sum(value),
      .by = c(
        "type",
        "months_waited_id",
        "period",
        "trust",
        "period_id"
      )
    ) |>
    dplyr::mutate(
      specialty = "Other - Total"
    )

  dplyr::bind_rows(rtt, other_total)
}

#' The latest 13 months of data for the providers in the latest RTT file
#' @noRd
build_rtt_12months <- function(rtt_24months, latest_month, provider_lkp) {
  first_month <- lubridate::add_with_rollback(
    latest_month,
    lubridate::period(months = -12)
  )

  rtt_24months |>
    dplyr::filter(
      period >= first_month,
      trust %in% provider_lkp
    )
}
