# Generates golden outputs for aggregate_and_format_raw_data() and
# replace_fun(), using the implementation at the time of running. The
# fixture is used by test-golden-aggregate.R to make sure that refactors
# (e.g. for performance) do not change the outputs.
#
# Run from the package root with:
#   source("tests/testthat/fixtures/make_golden.R")
# Only regenerate when a change in output is intended.

pkgload::load_all(quiet = TRUE)

make_golden_input <- function(seed = 2026) {
  set.seed(seed)

  trusts <- c(names(trust_lkp)[c(1:5, 100:104, 300:304)], "ZZZ_UNMATCHED")
  specialties <- c(
    "C_100",
    "C_110",
    "C_300",
    "C_502",
    "IP100", # matches the same regex as C_100
    "X02",
    "X05",
    "C_999",
    "ZZ_UNK" # matches no pattern
  )
  months_waited_levels <- c("<1", paste(0:23, 1:24, sep = "-"), "24+")
  periods <- seq(as.Date("2024-01-01"), as.Date("2024-12-01"), by = "months")

  compl_incompl <- tidyr::expand_grid(
    commissioner_org_code = c("A", "B"),
    trust = trusts,
    specialty = specialties,
    period = periods,
    type = c("Complete", "Incomplete"),
    months_waited = months_waited_levels
  )

  referrals <- tidyr::expand_grid(
    commissioner_org_code = c("A", "B"),
    trust = trusts,
    specialty = specialties,
    period = periods,
    type = "Referrals",
    months_waited = "<1"
  )

  data <- dplyr::bind_rows(compl_incompl, referrals)

  # drop rows at random so that complete() has gaps to fill
  data <- data[stats::runif(nrow(data)) > 0.4, ]

  # a period outside the requested date range
  out_of_range <- data[sample(nrow(data), 50), ]
  out_of_range$period <- as.Date("2023-11-01")

  data <- dplyr::bind_rows(data, out_of_range)
  data$value <- as.numeric(stats::rpois(nrow(data), 20))
  data$months_waited <- factor(data$months_waited, levels = months_waited_levels)

  # shuffle the rows
  data[sample(nrow(data)), ]
}

input <- make_golden_input()
min_date <- as.Date("2024-01-01")
max_date <- as.Date("2024-12-15")

scenarios <- list(
  default = list(
    data = input,
    trust_aggregate = NULL,
    specialty_aggregate = NULL,
    selected_specialties = NULL
  ),
  cron_style = list(
    data = input,
    trust_aggregate = NULL,
    specialty_aggregate = NULL,
    selected_specialties = replace_fun(
      unique(input$specialty),
      treatment_function_codes
    )
  ),
  character_months_waited = list(
    data = dplyr::mutate(input, months_waited = as.character(months_waited)),
    trust_aggregate = NULL,
    specialty_aggregate = NULL,
    selected_specialties = c("General Surgery", "Urology", "Gynaecology")
  ),
  aggregate_trust_specific_spec = list(
    data = dplyr::filter(input, specialty == "C_100"),
    trust_aggregate = "Aggregated",
    specialty_aggregate = "General Surgery",
    selected_specialties = "General Surgery"
  ),
  specific_trust_aggregate_spec = list(
    data = dplyr::filter(input, trust == input$trust[1]),
    trust_aggregate = "A trust",
    specialty_aggregate = "Aggregated",
    selected_specialties = NULL
  ),
  aggregate_both = list(
    data = input,
    trust_aggregate = "Aggregated",
    specialty_aggregate = "Aggregated",
    selected_specialties = "Aggregated"
  )
)

aggregate_outputs <- lapply(
  scenarios,
  \(s) {
    aggregate_and_format_raw_data(
      data = s$data,
      trust_aggregate = s$trust_aggregate,
      specialty_aggregate = s$specialty_aggregate,
      selected_specialties = s$selected_specialties,
      min_date = min_date,
      max_date = max_date
    )
  }
)

replace_inputs <- list(
  specialty = list(
    string_vector = c(
      "C_100", "IP100", "NP100", "AP100", "C_100", "C_300", "X01",
      "C_1000", "xC_100", NA, "ZZ_UNK", "C_999", "C_100", "X06"
    ),
    replacement_vector = treatment_function_codes
  ),
  trust = list(
    string_vector = c(
      rep(names(trust_lkp)[1:20], 3), NA, "ZZZ_UNMATCHED", "rff", "RFF"
    ),
    replacement_vector = trust_lkp
  ),
  chained = list(
    # "a" -> "b" then "b" -> "c", so "a" ends as "c"
    string_vector = c("a", "b", "c", "a", "ab", NA, "d", "d"),
    replacement_vector = c("a" = "b", "b" = "c", "[cd]" = "e")
  )
)

replace_outputs <- lapply(
  replace_inputs,
  \(r) replace_fun(r$string_vector, r$replacement_vector)
)

saveRDS(
  list(
    min_date = min_date,
    max_date = max_date,
    scenarios = scenarios,
    aggregate_outputs = aggregate_outputs,
    replace_inputs = replace_inputs,
    replace_outputs = replace_outputs
  ),
  file = "tests/testthat/fixtures/golden_aggregate.rds",
  compress = "xz"
)
