test_that("create_bridging_rda() exports valid asar table and figure rda files", {
  tmp <- tempfile("bridge_test_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  mod1 <- data.frame(
    label = c(rep("spawning_biomass", 3), rep("fishing_mortality", 3)),
    year = c(2018, 2019, 2020, 2018, 2019, 2020),
    era = rep("time", 6),
    estimate = c(2000, 2100, 2200, 0.45, 0.42, 0.40),
    uncertainty = rep(0.1, 6),
    season = NA,
    fleet = NA,
    sex = NA,
    area = NA
  )
  mod2 <- mod1
  mod2$estimate <- mod1$estimate * 1.1

  res <- create_bridging_rda(
    bridge_models = list("Prev Base" = mod1, "Updated Fleets" = mod2),
    step_descriptions = c("Previous accepted model", "Revised fleet definitions"),
    out_dir = tmp
  )

  expect_true(file.exists(fs::path(tmp, "tables", "bridging_steps_table.rda")))
  expect_true(file.exists(fs::path(tmp, "figures", "bridging_comparison_figure.rda")))
  expect_s3_class(res$table_rda$table, "gt_tbl")
  expect_s3_class(res$figure_rda$figure, "ggplot")
})
