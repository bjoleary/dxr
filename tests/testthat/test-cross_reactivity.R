test_that("cross_reactive_subgroup compares the subgroup to its complement", {
  # 80 negatives overall with 1 false positive; the subgroup holds 10 of them,
  # including the false positive. The complement is the other 70, all true.
  expect_equal(
    cross_reactive_subgroup(
      true_calls_overall = 79,
      false_calls_overall = 1,
      true_calls_subgroup = 9,
      false_calls_subgroup = 1,
      digits = 0.1,
      interval = 0.95
    ),
    proportion_difference(
      true_calls_1 = 70,
      false_calls_1 = 0,
      true_calls_2 = 9,
      false_calls_2 = 1,
      interval = 0.95,
      digits = 0.1
    )
  )
})
