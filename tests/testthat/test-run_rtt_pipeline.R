test_that("the pipeline definition can be loaded", {
  skip_if_not_installed("targets")

  manifest <- targets::tar_manifest(
    script = app_sys("_targets.R"),
    callr_function = NULL
  )

  expect_true(all(c("rtt_24months", "rtt_12months") %in% manifest$name))
})
