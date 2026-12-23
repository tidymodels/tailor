test_that("basic adjust_probability_threshold() usage works", {
  skip_if_not_installed("modeldata")
  library(modeldata)

  # fitting and predicting happens without raising conditions
  expect_no_condition(
    tlr <-
      tailor() |>
      adjust_probability_threshold(.1)
  )

  expect_no_condition(
    tlr_fit <- fit(
      tlr,
      two_class_example,
      outcome = c(truth),
      estimate = c(predicted),
      probabilities = c(Class1, Class2)
    )
  )

  expect_no_condition(
    tlr_pred <- predict(tlr_fit, two_class_example)
  )

  # classes are as expected
  expect_s3_class(tlr, "tailor")
  expect_s3_class(tlr_fit, "tailor")
  expect_s3_class(tlr_pred, "tbl_df")

  # column names are as expected
  expect_equal(colnames(two_class_example), colnames(tlr_pred))

  # calculations match those done manually
  manual_pred <- factor(ifelse(
    two_class_example$Class1 > .1,
    "Class1",
    "Class2"
  ))
  expect_equal(tlr_pred$predicted, manual_pred)
})

test_that("adjustment printing", {
  expect_snapshot(tailor() |> adjust_probability_threshold())
  expect_snapshot(tailor() |> adjust_probability_threshold(hardhat::tune()))

  skip_if_not_installed("modeldata")
  data("two_class_example", package = "modeldata")

  expect_snapshot(
    tailor() |>
      adjust_probability_threshold() |>
      fit(
        two_class_example,
        outcome = c(truth),
        estimate = c(predicted),
        probabilities = c(Class1, Class2)
      )
  )
})

test_that("tunable", {
  tlr <-
    tailor() |>
    adjust_probability_threshold(.1)
  adj_param <- tunable(tlr$adjustments[[1]])
  expect_equal(adj_param$name, "threshold")
  expect_true(all(adj_param$source == "tailor"))
  expect_true(is.list(adj_param$call_info))
  expect_equal(nrow(adj_param), 1)
  expect_equal(
    names(adj_param),
    c("name", "call_info", "source", "component", "component_id")
  )
})

test_that("required packages", {
  tlr <-
    tailor() |>
    adjust_probability_threshold(.1)

  expect_equal(required_pkgs(tlr), "tailor")
})

test_that("adjust_probability_threshold() errors on multiclass data", {
  skip_if_not_installed("modeldata")
  data("hpc_cv", package = "modeldata")

  tlr <- tailor() |> adjust_probability_threshold(0.8)

  expect_snapshot(
    error = TRUE,
    fit(
      tlr,
      .data = hpc_cv,
      outcome = obs,
      estimate = pred,
      probabilities = c(VF, F, M, L)
    )
  )

  # multiclass outcome even if only 2 probability columns are supplied
  expect_snapshot(
    error = TRUE,
    fit(
      tlr,
      .data = hpc_cv,
      outcome = obs,
      estimate = pred,
      probabilities = c(VF, F)
    )
  )

  # binary outcome/probabilities but multiclass estimate at predict() time
  data("two_class_example", package = "modeldata")
  tlr_fit <- fit(
    tlr,
    two_class_example,
    outcome = truth,
    estimate = predicted,
    probabilities = c(Class1, Class2)
  )
  bad_new_data <- two_class_example
  bad_new_data$predicted <- factor(
    bad_new_data$predicted,
    levels = c("Class1", "Class2", "Class3")
  )
  expect_snapshot(
    error = TRUE,
    predict(tlr_fit, bad_new_data)
  )
})

test_that("adjust_probability_threshold() errors when appended to multiclass tailor", {
  skip_if_not_installed("probably")
  skip_if_not_installed("modeldata")
  data("hpc_cv", package = "modeldata")

  expect_snapshot(
    error = TRUE,
    tailor() |>
      adjust_probability_calibration("none") |>
      adjust_probability_threshold(0.8) |>
      fit(
        .data = hpc_cv,
        outcome = obs,
        estimate = pred,
        probabilities = c(VF, F, M, L)
      )
  )

  tlr_mlt <- tailor() |>
    adjust_probability_calibration("none") |>
    fit(
      .data = hpc_cv,
      outcome = obs,
      estimate = pred,
      probabilities = c(VF, F, M, L)
    )

  expect_snapshot(
    error = TRUE,
    tlr_mlt |> adjust_probability_threshold(0.8)
  )
})
