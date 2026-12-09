testthat::test_that("S7 domain types enforce strict property types and reject unknown fields", {
  est <- new_weight_estimate(lower_grams = 100L, median_grams = 250L, upper_grams = 500L, confidence = 0.75)
  testthat::expect_true(inherits(est, "S7_object"))
  testthat::expect_true(inherits(est, "weight_estimate"))
  testthat::expect_equal(est@median_grams, 250L)

  testthat::expect_error(est@nonexistent_field)
  testthat::expect_error(est@median_grams <- "not-an-integer")
  testthat::expect_error(est@upper_grams <- 10L)

  out <- new_scoring_outcome("SCORED")
  testthat::expect_true(inherits(out, "S7_object"))
  testthat::expect_equal(out@code, 1L)
  testthat::expect_error(out@name <- "INVALID_OUTCOME")

  cand <- new_category_suggestion("footwear", "Footwear", 0.92)
  res <- new_category_suggest_result(
    outcome = out,
    model_id = "kinetix-category-suggest-lgb",
    model_version = "1.0.0",
    suggestions = list(cand)
  )
  testthat::expect_true(inherits(res, "S7_object"))
  testthat::expect_equal(res@suggestions[[1L]]@category_slug, "footwear")
  testthat::expect_error(
    new_category_suggest_result(
      outcome = out,
      suggestions = list("not-a-category-suggestion")
    )
  )
})
