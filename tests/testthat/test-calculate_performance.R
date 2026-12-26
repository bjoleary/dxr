test_that("calculate_performance works", {
  expect_equal(
    object = calculate_performance(nci_1, test_eval),
    expected =
      list(
        ppa =
          structure(
            list(
              analyte = "IgG", ppa_estimate = 0.9,
              ppa_estimate_percent = "90.0%", ppa_ratio = "27/30",
              ppa_lower = 0.743789174208159,
              ppa_lower_percent = "74.4%", ppa_upper = 0.965400111252666,
              ppa_upper_percent = "96.5%",
              ppa_confidence_interval = "(95% CI: 74.4%; 96.5%)",
              ppa_string_two_line = "90.0% (27/30) \n(95% CI: 74.4%; 96.5%)",
              ppa_string = "27/30 = 90.0% (95% CI: 74.4%; 96.5%)"),
            row.names = c(NA, -1L),
            class = c("tbl_df", "tbl", "data.frame")),
        npa =
          structure(
            list(
              analyte = "IgG", npa_estimate = 1, npa_estimate_percent = "100%",
              npa_ratio = "80/80", npa_lower = 0.954181870464473,
              npa_lower_percent = "95.4%",
              npa_upper = 1, npa_upper_percent = "100%",
              npa_confidence_interval = "(95% CI: 95.4%; 100%)",
              npa_string_two_line = "100% (80/80) \n(95% CI: 95.4%; 100%)",
              npa_string = "80/80 = 100% (95% CI: 95.4%; 100%)"),
            row.names = c(NA, -1L),
            class = c("tbl_df", "tbl", "data.frame")),
        summary =
          structure(
            list(
              performance_measure = c("IgG PPA", "IgG NPA"),
              estimate = c("27/30 = 90.0% (95% CI: 74.4%; 96.5%)",
                           "80/80 = 100% (95% CI: 95.4%; 100%)")),
            row.names = c(NA, -2L),
            class = c("tbl_df", "tbl", "data.frame")
            )
      )
  )
})

test_that("calculate_performance works with multiple analytes", {
  # Start from the example data (IgG and IgM give identical results), then
  # change one result per analyte so a mix-up between analytes would show.
  panel <- dxr::example_panel_1
  evaluation <- dxr::example_evaluation_1
  truth <-
    panel$panel_table |>
    dplyr::select("sample", "analyte", "qualitative_truth")
  results <-
    evaluation$evaluation_table |>
    dplyr::left_join(
      evaluation$sample_blinding,
      by = c("sample" = "evaluation_sample_id")
    ) |>
    dplyr::left_join(
      truth,
      by = c("panel_sample_id" = "sample", "analyte" = "analyte")
    )
  # One IgM true positive becomes a false negative: IgM PPA 27/30 -> 26/30
  igm_tp <-
    which(
      results$analyte == "IgM" &
        results$qualitative_truth == "Positive" &
        results$qualitative_result == "Positive"
    )[[1]]
  # One IgG true negative becomes a false positive: IgG NPA 80/80 -> 79/80
  igg_tn <-
    which(
      results$analyte == "IgG" &
        results$qualitative_truth == "Negative" &
        results$qualitative_result == "Negative"
    )[[1]]
  evaluation$evaluation_table$qualitative_result[[igm_tp]] <- "Negative"
  evaluation$evaluation_table$qualitative_result[[igg_tn]] <- "Positive"

  performance <- calculate_performance(panel, evaluation)

  ppa <- performance$ppa
  npa <- performance$npa
  expect_setequal(ppa$analyte, c("IgG", "IgM"))
  expect_setequal(npa$analyte, c("IgG", "IgM"))
  expect_equal(ppa$ppa_ratio[ppa$analyte == "IgG"], "27/30")
  expect_equal(ppa$ppa_ratio[ppa$analyte == "IgM"], "26/30")
  expect_equal(npa$npa_ratio[npa$analyte == "IgG"], "79/80")
  expect_equal(npa$npa_ratio[npa$analyte == "IgM"], "80/80")
  expect_equal(ppa$ppa_estimate[ppa$analyte == "IgM"], 26 / 30)
  expect_equal(npa$npa_estimate[npa$analyte == "IgG"], 79 / 80)
  expect_equal(nrow(performance$summary), 4)
})
