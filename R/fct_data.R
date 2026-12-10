#' data with progress bar
#'
#' @description Adds a progress bar to the NHSRtt get_rtt_data function
#'
#' @return A tibble of all the data required for modelling
#' @importFrom NHSRtt get_rtt_data
#' @importFrom purrr imap list_rbind
#' @importFrom stats setNames
#' @importFrom lubridate floor_date
#' @noRd
get_rtt_data_with_progress <- function(
  date_start,
  date_end,
  trust_parent_codes = NULL,
  commissioner_parent_codes = NULL,
  commissioner_org_codes = NULL,
  trust_codes = NULL,
  specialty_codes = NULL,
  progress
) {
  all_dates <- seq(
    from = lubridate::floor_date(
      date_start,
      unit = "months"
    ),
    to = lubridate::floor_date(
      date_end,
      unit = "months"
    ),
    by = "months"
  ) |>
    (\(x) {
      setNames(
        x,
        nm = seq_len(
          length(x)
        )
      )
    })()

  if ("X01" %in% specialty_codes) {
    # translate "Other - Total" to all the individual specialties so all of the "Other" data is downloaded
    specialty_codes_input <- c(
      setdiff(specialty_codes, "X01"),
      paste0("X0", 1:6)
    )
  } else {
    specialty_codes_input <- specialty_codes
  }

  monthly_rtt <- all_dates |>
    purrr::imap(
      \(x, idx) {
        progress$set(value = as.numeric(idx))
        NHSRtt::get_rtt_data(
          date_start = x,
          date_end = x,
          trust_parent_codes = trust_parent_codes,
          trust_codes = trust_codes,
          commissioner_parent_codes = commissioner_parent_codes,
          commissioner_org_codes = commissioner_org_codes,
          specialty_codes = specialty_codes_input
        )
      }
    ) |>
    purrr::list_rbind()

  if (identical(specialty_codes, "X01")) {
    # replace all of the Other category codes to the "Other - Total" code
    monthly_rtt <- monthly_rtt |>
      mutate(specialty = "X01")
  }

  return(monthly_rtt)
}


#' Post-download data processing function
#'
#' Summarises the data with summarise_raw_data() and then pads it with
#' pad_summarised_data()
#'
#' @param data tibble as returned by the get_rtt_data_with_progress() function
#' @inheritParams summarise_raw_data
#' @inheritParams pad_summarised_data
#'
#' @returns table with fields for trust, specialty, type, period, period_id,
#'   months_waited_id and value
#' @noRd
aggregate_and_format_raw_data <- function(
  data,
  specialty_aggregate = NULL,
  trust_aggregate = NULL,
  selected_specialties = NULL,
  min_date,
  max_date
) {
  data |>
    summarise_raw_data(
      specialty_aggregate = specialty_aggregate,
      trust_aggregate = trust_aggregate
    ) |>
    pad_summarised_data(
      selected_specialties = selected_specialties,
      min_date = min_date,
      max_date = max_date
    )
}

#' Summarise the raw data by trust, specialty, period, type and
#' months_waited_id
#'
#' @param data tibble as returned by the get_rtt_data_with_progress() function
#' @param specialty_aggregate can take the value "Aggregate", which will
#'   aggregate the specialties into one called "Aggregate". Otherwise, all of
#'   the specialties in the dataset will remain in the resulting table
#' @param trust_aggregate can take the value "Aggregate", which will aggregate
#'   the trusts into one called "Aggregate". Otherwise, all of the trusts in the
#'   dataset will remain in the resulting table
#'
#' @details The commissioner (and any other) fields are summed away, the
#'   months waited are converted to ids (pooling at 12+ months), and the trust
#'   and specialty codes are replaced with their names. As every group lies
#'   within a single period, summarising the data one period at a time and
#'   combining the results (in period order) gives an identical result to
#'   summarising all of the data at once.
#'
#' @importFrom NHSRtt convert_months_waited_to_id
#'
#' @returns tibble with fields for trust, specialty, period, type,
#'   months_waited_id and value
#' @noRd
summarise_raw_data <- function(
  data,
  specialty_aggregate = NULL,
  trust_aggregate = NULL
) {
  # aggregate away the commissioner (and any other) fields
  # (as.data.table() makes a copy, so the input data is not modified)
  data <- data.table::as.data.table(data)[,
    list(value = sum(value)),
    by = c(
      "trust",
      "specialty",
      "period",
      "months_waited",
      "type"
    )
  ]

  # convert the months_waited to an id, only processing the unique values as
  # this is a regex based conversion
  unique_months_waited <- unique(data$months_waited)
  data[,
    months_waited_id := NHSRtt::convert_months_waited_to_id(
      unique_months_waited,
      12 # this pools the data at 12+ months (this can be a user input in the future)
    )[match(months_waited, unique_months_waited)]
  ]

  if (any(is.null(trust_aggregate), trust_aggregate != "Aggregated")) {
    data[, trust := replace_fun(trust, trust_lkp)]
  } else {
    data[, trust := "Aggregated"]
  }

  if (any(is.null(specialty_aggregate), specialty_aggregate != "Aggregated")) {
    data[, specialty := replace_fun(specialty, treatment_function_codes)]
  } else {
    data[, specialty := "Aggregated"]
  }

  data <- data[,
    list(value = sum(value)),
    by = c(
      "trust",
      "specialty",
      "period",
      "type",
      "months_waited_id"
    )
  ]

  # converting to a data.frame by reference first avoids as_tibble() copying
  # the whole table
  data.table::setDF(data)

  return(dplyr::as_tibble(data))
}

#' Pad the summarised data so that every combination of trust, specialty,
#' type, months_waited_id and period is present, and add period_id
#'
#' @param data tibble as returned by summarise_raw_data()
#' @param selected_specialties character vector of specialties that are expected
#'   in the final table
#' @param min_date the minimum date for the resulting table
#' @param max_date the maximum date for the resulting table
#'
#' @details Missing combinations are filled with a value of 0. Rows are
#'   returned in the following order: first, the "Referrals" rows for every
#'   combination of selected specialty, period and trust (ordered by
#'   specialty, period, trust); then the "Complete" and "Incomplete" rows for
#'   every combination of selected specialty, type, months_waited_id, period
#'   and trust (ordered in that sequence); then any remaining rows (eg,
#'   specialties that aren't in selected_specialties) ordered by trust,
#'   specialty, type, months_waited_id and period. period_id is the row number
#'   within each trust, specialty, type and months_waited_id.
#'
#' @returns table with fields for trust, specialty, type, period, period_id,
#'   months_waited_id and value
#' @noRd
pad_summarised_data <- function(
  data,
  selected_specialties = NULL,
  min_date,
  max_date
) {
  # sorted unique values (C-locale sort, NAs last)
  sorted_unique <- function(x) {
    sort(unique(x), na.last = TRUE, method = "radix")
  }

  if (is.null(selected_specialties)) {
    selected_specialties <- unname(treatment_function_codes)
  }

  data <- data.table::as.data.table(data)

  # build the full set of combinations that need to be present
  all_specialties <- sorted_unique(selected_specialties)
  all_periods <- seq(
    from = min_date,
    to = lubridate::floor_date(max_date, unit = "months"),
    by = "months"
  ) |>
    sorted_unique()
  all_trusts <- sorted_unique(data$trust)

  referrals_grid <- data.table::CJ(
    specialty = all_specialties,
    type = "Referrals",
    months_waited_id = 0,
    period = all_periods,
    trust = all_trusts,
    sorted = FALSE,
    unique = FALSE
  )

  waits_grid <- data.table::CJ(
    specialty = all_specialties,
    type = c("Complete", "Incomplete"),
    months_waited_id = sorted_unique(data$months_waited_id),
    period = all_periods,
    trust = all_trusts,
    sorted = FALSE,
    unique = FALSE
  )

  # the full grid is already in the required order: the referrals come first,
  # followed by the completes and incompletes
  full_grid <- rbind(referrals_grid, waits_grid)
  rm(referrals_grid, waits_grid)

  key_cols <- c("specialty", "type", "months_waited_id", "period", "trust")

  # fill in the grid's values from the data. This is done by reference to
  # avoid copying the (large) grid. vector() gives a zero of the same type as
  # the value field
  full_grid[, value := vector(typeof(data$value), 1L)]
  full_grid[data, value := i.value, on = key_cols]

  # rows that aren't in the grid (eg, specialties that aren't in
  # selected_specialties) go after the grid rows
  extra_rows <- data[!full_grid, on = key_cols]
  rm(data)

  if (nrow(extra_rows) > 0) {
    data.table::setorder(
      extra_rows,
      trust,
      specialty,
      type,
      months_waited_id,
      period,
      na.last = TRUE
    )
    data <- rbind(full_grid, extra_rows, use.names = TRUE)
  } else {
    data <- full_grid
  }
  rm(full_grid, extra_rows)

  data[is.na(value), value := 0]

  # we need period_id for later steps
  data[,
    period_id := seq_len(.N),
    by = c(
      "trust",
      "specialty",
      "type",
      "months_waited_id"
    )
  ]

  data.table::setcolorder(data, c(key_cols, "value", "period_id"))

  # converting to a data.frame by reference first avoids as_tibble() copying
  # the whole table
  data.table::setDF(data)

  return(dplyr::as_tibble(data))
}

#' Raw data often only contains values where they exist. This function
#' expands the raw data so there are 0 values for periods that no
#' counts existed. It also makes sure period and period_id are consistent
#' between each specialty/trust combination
#' @param raw_data table of referrals, competes and incompletes (as different
#'   types); data needs the following field names: trust, specialty, period_id,
#'   type, months_waited_id, value
#' @param max_months_waited integer; the stock to pool the stocks that have
#'   waited longer into
clean_raw_data <- function(raw_data, max_months_waited = 12) {
  # raw_data currently doesn't have a 1 to 1 relationship period-period_id because
  # some specialties have small numbers so they are missing, therefore
  # we must create a consistent lkp here
  all_periods <- raw_data |>
    dplyr::filter(!is.na(.data$specialty)) |>
    dplyr::pull(.data$period) |>
    range() |>
    (\(x) {
      seq(
        from = x[1],
        to = x[2],
        by = "months"
      )
    })()

  period_lkp <- tibble(
    period = all_periods
  ) |>
    dplyr::mutate(
      period_id = dplyr::row_number()
    )

  raw_data <- raw_data |>
    select(!c("period_id"))

  raw_data <- raw_data |>
    tidyr::complete(
      type,
      months_waited_id = 0:max_months_waited,
      period = all_periods,
      tidyr::nesting(trust, specialty),
      fill = list(value = 0)
    ) |>
    dplyr::anti_join(
      tibble(
        type = "Referrals",
        months_waited_id = seq_len(max_months_waited)
      ),
      by = c("type", "months_waited_id")
    ) |>
    left_join(period_lkp, by = "period")

  return(raw_data)
}

#' convert string to date format, but check on format of string before
#' conversion. If format is unrecognised then the function returns "ambiguous
#' date format".
#'
#' @details accepts date formats "dd/mm/yyyy" and "yyyy-mm-dd"
#' @noRd
convert_to_date <- function(char_vector) {
  # Attempt conversion from "dd/mm/yyyy" format
  dates_format1 <- as.Date(char_vector, format = "%d/%m/%Y")

  # Attempt conversion from "yyyy-mm-dd" format
  dates_format2 <- as.Date(char_vector, format = "%Y-%m-%d")

  # Check if NAs are produced by first conversion
  if (all(!is.na(dates_format1))) {
    return(dates_format1)
  } else if (all(!is.na(dates_format2))) {
    return(dates_format2)
  } else {
    NAs_format1 <- sum(is.na(dates_format1))
    NAs_format2 <- sum(is.na(dates_format2))

    if (NAs_format1 > NAs_format2) {
      final_vector <- dates_format2
    } else if (NAs_format2 > NAs_format1) {
      final_vector <- dates_format1
    } else {
      final_vector <- rep("Ambiguous date format", length(char_vector))
    }
  }

  return(final_vector)
}

#' check the data imported into the app
#' @importFrom dplyr everything
#' @param imported_data a tibble with columns of period, type, value and
#'   months_waited_id
#' @param steady_state boolean T F as to whether include check for if it
#'   is an input for the Steady state calculation. Default FALSE.
#' @return list with two items; a message describing the outputs of the check,
#'   and the resulting data tibble (which will be NULL if the checks have
#'   failed)
check_imported_data <- function(imported_data, steady_state = F) {
  # check the data has some rows
  if (nrow(imported_data) == 0) {
    msg <- "Error: no rows in the input data"
    data_checked <- NULL

    return(
      list(
        msg = msg,
        imported_data_checked = data_checked
      )
    )
  }

  # Check if required columns exist
  required_cols <- c("period", "type", "value", "months_waited_id")
  missing_cols <- setdiff(required_cols, names(imported_data))

  if (length(missing_cols) > 0) {
    msg <- paste(
      "Error: Missing required columns:",
      paste(missing_cols, collapse = ", ")
    )
    data_checked <- NULL

    return(
      list(
        msg = msg,
        imported_data_checked = data_checked
      )
    )
  }

  # check the dates in the period column
  if (any(is.na(imported_data$period))) {
    msg <- "Data not loaded. An ambiguous date format was used in the provided file. Accepted date formats are 'dd/mm/yyyy' and 'yyyy-mm-dd'."
    data_checked <- NULL

    return(
      list(
        msg = msg,
        imported_data_checked = data_checked
      )
    )
  }

  # check dates are the 1st of the month
  if (!all(lubridate::day(imported_data$period) == 1)) {
    msg <- "Data not loaded. Dates in file must be the 1st of the month, representing the month ahead."
    data_checked <- NULL

    return(
      list(
        msg = msg,
        imported_data_checked = data_checked
      )
    )
  }

  # Check if 'type' column has valid values
  valid_types <- c("Referrals", "Incomplete", "Complete")
  invalid_types <- setdiff(unique(imported_data$type), valid_types)

  if (length(invalid_types) > 0) {
    msg <- paste(
      "Error: Invalid values in 'type' column:",
      paste(invalid_types, collapse = ", "),
      ". Only 'Referral', 'Incomplete', and 'Complete' are allowed."
    )
    data_checked <- NULL

    return(
      list(
        msg = msg,
        imported_data_checked = data_checked
      )
    )
  }

  # check all Referrals data have months_waited_id == 0
  referral_months_waited <- imported_data |>
    filter(.data$type == "Referrals") |>
    dplyr::pull(.data$months_waited_id) |>
    unique()

  check_referral_months <- setdiff(
    referral_months_waited,
    0
  )

  if (length(check_referral_months) > 0) {
    msg <- "Referral records must have only months_waited_id equal to 0."
    data_checked <- NULL

    return(
      list(
        msg = msg,
        imported_data_checked = data_checked
      )
    )
  }

  # check incompletes have same number of periods as completes
  incompletes_periods <- imported_data |>
    filter(.data$type == "Incomplete") |>
    dplyr::distinct(.data$period, .data$months_waited_id) |>
    dplyr::arrange(.data$period, .data$months_waited_id)

  completes_periods <- imported_data |>
    filter(.data$type == "Complete") |>
    dplyr::distinct(.data$period, .data$months_waited_id) |>
    dplyr::arrange(.data$period, .data$months_waited_id)

  if (!identical(incompletes_periods, completes_periods)) {
    msg <- "Incomplete data must have same combinations of periods and months_waited_ids as complete data."
    data_checked <- NULL

    return(
      list(
        msg = msg,
        imported_data_checked = data_checked
      )
    )
  }

  if (steady_state) {
    # for steady state we have two extra checks - that the right columns are there
    has_description <- "description" %in% names(imported_data)
    has_trust_and_specialty <- all(
      c("trust", "specialty") %in% names(imported_data)
    )
    if (!(has_description || has_trust_and_specialty)) {
      msg <- "Data must contain either a 'description' column, or both 'trust' and 'specialty' columns."
      data_checked <- NULL
      return(
        list(
          msg = msg,
          imported_data_checked = data_checked
        )
      )
    }
    # check there are no blanks values
    bad <- imported_data |>
      summarise(across(
        everything(),
        ~ {
          i <- which(is.na(.) | . == "")[1]
          if (is.na(i)) NA_integer_ else i
        }
      )) |>
      pivot_longer(everything(), names_to = "col", values_to = "row") |>
      filter(!is.na(row))
    if (nrow(bad) > 0) {
      msg <- paste0(
        "Data has blanks - blank/NA found in: ",
        paste0(
          bad$col,
          " (first row with blank: ",
          bad$row,
          ")",
          collapse = ", "
        )
      )
      data_checked <- NULL
      return(
        list(
          msg = msg,
          imported_data_checked = data_checked
        )
      )
    }
    # check there are no missing months - first for type Incomplete and Complete
    type_vals_expected <- c("Incomplete", "Complete")

    bad <- imported_data |>
      filter(type != "Referrals") |>
      group_by(period, months_waited_id) |>
      summarise(
        missing = list(setdiff(type_vals_expected, unique(type))),
        .groups = "drop"
      ) |>
      filter(lengths(missing) > 0)

    if (nrow(bad) > 0) {
      msg <-
        paste0(
          "Missing type(s): ",
          paste0(
            bad$period,
            "/",
            bad$months_waited_id,
            " -> ",
            sapply(bad$missing, paste, collapse = "|"),
            collapse = "; "
          )
        )
      data_checked <- NULL
      return(
        list(
          msg = msg,
          imported_data_checked = data_checked
        )
      )
    }

    # check referrals have all values
    bad <- imported_data |>
      group_by(across(-c("type", "months_waited_id", "value"))) |>
      summarise(
        n_referrals = sum(type == "Referrals" & months_waited_id == 0)
      ) |>
      filter(.data$n_referrals != 1)
    if (nrow(bad) > 0) {
      msg <-
        paste0(
          "Missing (or duplicate) Referral data for ",
          paste0(
            bad$period,
            collapse = "; "
          )
        )
      data_checked <- NULL
      return(
        list(
          msg = msg,
          imported_data_checked = data_checked
        )
      )
    }
  }
  # If we got here, the data is valid
  data_checked <- imported_data
  check_outputs <- list(
    msg = "Data successfully loaded!",
    imported_data_checked = data_checked
  )

  return(check_outputs)
}

#' update the sample data to finish at the final month of the available online data
#' @param final_month the final month of the available online data
#' @return a tibble with the updated sample data
#' @noRd
update_sample_data <- function(final_month) {
  #sample_data is an internal data object
  sample_data_mnths <- unique(sample_data[["period"]]) |>
    sort()
  months_in_sample_data <- length(sample_data_mnths)
  calculated_first_month <- final_month %m-%
    months(months_in_sample_data - 1)

  mnth_lkp <- dplyr::tibble(
    period = sample_data_mnths,
    period_new = seq(
      from = calculated_first_month,
      to = final_month,
      by = "months"
    )
  )

  final_sample_data <- sample_data |>
    left_join(
      mnth_lkp,
      by = join_by(
        period
      )
    ) |>
    dplyr::select(
      period = "period_new",
      "months_waited_id",
      "type",
      "value"
    )

  return(final_sample_data)
}

#' function that splits the calibration data into two halves and returns
#' a dataset that models the second half from the first half
#' @param data the processed calibration data
#' @param referrals_uplift logical; whether the referrals should be uplifted if they appear under-reported
#' @return a tibble with the processed data
#' @noRd
split_and_model_calibration_data <- function(data, referrals_uplift) {
  # order the data by period and months_waited_id
  data <- data |>
    arrange(
      .data$period,
      .data$months_waited_id
    )

  # determine the months in the first half of the data
  all_periods <- sort(unique(data$period))
  # note, all_periods includes t0 to enable the incompletes for the beginning of model calibration.
  # This isn't intuitive for the user based on their selection, so it should still be included in the
  # calibration process, but omitted from the display of results and treated as if that first
  # period isn't included
  if (length(all_periods) %% 2 == 0) {
    first_half_periods <- all_periods[1:((length(all_periods) / 2) + 1)]
  } else {
    first_half_periods <- all_periods[1:((length(all_periods) + 1) / 2)]
  }

  # calibrate model on first half of data
  # first, create the calibration dataset
  first_half_data <- data |>
    filter(
      .data$period %in% first_half_periods
    )

  if (isTRUE(referrals_uplift)) {
    # calculate the referrals uplift value by calibrating the parameters
    # with redistribute_m0_reneges set to FALSE
    referrals_uplift_value <- calibrate_parameters(
      first_half_data,
      max_months_waited = 12,
      redistribute_m0_reneges = FALSE,
      referrals_uplift = NULL,
      allow_negative_params = TRUE
    ) |>
      tidyr::unnest("params") |>
      dplyr::filter(
        .data$months_waited_id == 0
      ) |>
      dplyr::pull(.data$renege_param)

    # check whether the referrals uplift value is negative
    if (referrals_uplift_value < 0) {
      referrals_uplift_value <- abs(
        referrals_uplift_value
      )
    } else {
      referrals_uplift_value <- 0
    }
  } else {
    referrals_uplift_value <- 0
  }

  referrals_uplift <- dplyr::tibble(
    trust = unique(first_half_data$trust),
    specialty = unique(first_half_data$specialty),
    referrals_uplift = referrals_uplift_value
  )

  # calculate the modelling parameters using the uplifted referrals
  params <- calibrate_parameters(
    first_half_data,
    max_months_waited = 12,
    redistribute_m0_reneges = FALSE,
    referrals_uplift = referrals_uplift,
    allow_negative_params = FALSE
  )

  # apply parameters to projections
  # first, create the second half of the data
  second_half_data <- data |>
    filter(
      !.data$period %in% first_half_periods
    )

  # second, extract the referrals for the projected period
  adjusted_projection_referrals <- second_half_data |>
    filter(
      .data$type == "Referrals"
    ) |>
    pull(.data$value) |>
    (\(x) x + (x * referrals_uplift_value))()

  # third, extract the treatment capacity for the projected period
  projection_capacity <- second_half_data |>
    filter(
      .data$type == "Complete"
    ) |>
    summarise(
      value = sum(.data$value),
      .by = c("specialty", "trust", "type", "period", "period_id")
    ) |>
    pull(.data$value)

  # fourth, extract the incompletes for the start of the projected period
  t0_incompletes <- first_half_data |>
    filter(
      .data$type == "Incomplete",
      .data$period == max(.data$period)
    ) |>
    select(
      "months_waited_id",
      incompletes = "value"
    )

  # fifth, apply the parameters to the projection data
  projection_calcs <- NHSRtt::apply_params_to_projections(
    capacity_projections = projection_capacity,
    referrals_projections = adjusted_projection_referrals,
    incomplete_pathways = t0_incompletes,
    renege_capacity_params = params$params[[1]],
    max_months_waited = 12
  ) |>
    select(
      "period_id",
      "months_waited_id",
      modelled_incompletes = "incompletes"
    ) |>
    mutate(
      period_id = .data$period_id + max(first_half_data$period_id)
    )

  # filter original data for incompletes
  original_incompletes <- data |>
    filter(
      .data$type == "Incomplete"
    ) |>
    select(
      "period_id",
      "months_waited_id",
      original = "value"
    )

  # calculate the mean average percentage error
  modelled_incompletes <- projection_calcs |>
    left_join(
      original_incompletes,
      by = join_by(
        period_id,
        months_waited_id
      )
    )

  return(modelled_incompletes)
}


#' function to determine the mean absolute percentage error for the calibration data period
#' @param data the output of the split_and_model_calibration_data function
#' @importFrom dplyr summarise pull
#' @importFrom rlang .data
#' @return a string indicating the mean absolute percentage error (above 0%) or the mean
#'   absolute error (if any of the original values are 0 in the waiting list)
#' @noRd
error_calc <- function(data, target_bin = 4) {
  summarise_error <- function(data, nsmall = 0) {
    data |>
      summarise(
        MAE = format(
          round(
            mean(
              abs(.data$original - .data$modelled_incompletes),
              na.rm = TRUE
            ),
            nsmall
          ),
          nsmall = nsmall,
          big.mark = ","
        ),
        MAPE = mean(
          abs(.data$original - .data$modelled_incompletes) / .data$original,
          na.rm = TRUE
        ) *
          100
      )
  }

  # calculate the compartmental error --------------------------------------

  error_compartment <- data |>
    summarise_error() |>
    mutate(
      `Scope of metric` = "Waiting list size (by months waited)",
      .before = "MAE"
    )

  # calculate the error on the overall WL size -----------------------------
  error_wl_size <- data |>
    dplyr::summarise(
      across(c("original", "modelled_incompletes"), sum),
      .by = "period_id"
    ) |>
    summarise_error() |>
    mutate(`Scope of metric` = "Overall waiting list size", .before = "MAE")

  # calculate the error on the performance metric --------------------------

  performance_wl_original <- data |>
    rename(
      period = "period_id",
      value = "original"
    ) |>
    calc_performance(target_bin = target_bin) |>
    rename(original = "prop")

  performance_wl_modelled <- data |>
    rename(
      period = "period_id",
      value = "modelled_incompletes"
    ) |>
    calc_performance(target_bin = target_bin) |>
    rename(modelled_incompletes = "prop")

  error_performance <- performance_wl_original |>
    left_join(performance_wl_modelled, by = "period") |>
    mutate(across(c("original", "modelled_incompletes"), \(x) x * 100)) |>
    summarise_error(nsmall = 1) |>
    mutate(`Scope of metric` = "18 week performance (% pts)", .before = "MAE")

  output <- bind_rows(
    error_wl_size,
    error_performance,
    error_compartment
  ) |>
    mutate(
      MAE = case_when(
        is.na(.data$MAE) ~ "",
        .default = as.character(.data$MAE)
      ),
      MAPE = case_when(
        is.infinite(.data$MAPE) ~ "",
        .default = paste0(round(.data$MAPE, 1), "%")
      )
    )

  return(output)
}
