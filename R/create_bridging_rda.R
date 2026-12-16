utils::globalVariables(c("Model", "Quantity", "year", "estimate"))

#' Create standardized bridging analysis table and figure RDA files
#'
#' Compiles a named list of standardized model output data frames (such as those
#' produced by `stockplotr::convert_output()`) representing sequential bridging
#' steps from a previous assessment to a new base model, and exports
#' `asar`-compatible RDA files into `tables/` and `figures/` for automatic
#' inclusion via [create_tables_doc()] and [create_figures_doc()].
#'
#' @param bridge_models Named list. Standardized model output `data.frame`s
#'   matching the `stockplotr::convert_output()` schema (columns `label`,
#'   `year`, `era`, `estimate`, `uncertainty`, and factor columns). List names
#'   are used as ordered step labels. Required.
#' @param step_descriptions Character vector or `NULL`. Descriptions of what
#'   changed in each sequential bridge run (must match the length of
#'   `bridge_models` when supplied).
#'
#' Default: `r paste(deparse(formals(create_bridging_rda)[["step_descriptions"]]), collapse = " ")`
#'
#' @param out_dir Path. Parent directory where `tables/` and `figures/`
#'   subdirectories are created or populated.
#'
#' Default: `r paste(deparse(formals(create_bridging_rda)[["out_dir"]]), collapse = " ")`
#'
#' @param table_caption String. Caption for the bridging steps summary table.
#'
#' Default: `r paste(deparse(formals(create_bridging_rda)[["table_caption"]]), collapse = " ")`
#'
#' @param figure_caption String. Caption for the stepwise spawning biomass and
#'   fishing mortality comparison figure.
#'
#' Default: `r paste(deparse(formals(create_bridging_rda)[["figure_caption"]]), collapse = " ")`
#'
#' @param figure_alt_text String. Alternative text describing the bridging
#'   figure for PDF accessibility.
#'
#' Default: `r paste(deparse(formals(create_bridging_rda)[["figure_alt_text"]]), collapse = " ")`
#'
#' @details
#' Each element of `bridge_models` is filtered to aggregate time-series rows
#' (`era == "time"`) to extract spawning biomass (`spawning_biomass`) and
#' fishing mortality (`fishing_mortality`) trajectories alongside terminal-year
#' point estimates. The resulting `gt` summary table and `ggplot2` two-panel
#' trajectory plot are saved in the standard `rda` list structure expected by
#' `asar`.
#'
#' @returns Invisibly returns a named list containing `table_rda` and
#'   `figure_rda`. Writes `tables/bridging_steps_table.rda` and
#'   `figures/bridging_comparison_figure.rda` inside `out_dir`.
#'
#' @seealso [create_tables_doc()], [create_figures_doc()], [create_template()]
#' @export
#'
#' @examples
#' \dontrun{
#' create_bridging_rda(
#'   bridge_models = list(
#'     "2020 Base" = prev_std_out,
#'     "+ New Executable" = exec_std_out,
#'     "+ Updated Fleets & Data" = new_std_out
#'   ),
#'   step_descriptions = c(
#'     "Previous accepted benchmark model",
#'     "Upgrade modeling platform executable with identical inputs",
#'     "Incorporate revised fleet structure and data through terminal year"
#'   )
#' )
#' }
create_bridging_rda <- function(
    bridge_models,
    step_descriptions = NULL,
    out_dir = getwd(),
    table_caption = "Sequential bridging steps from the previous assessment model to the current base model, with terminal-year spawning biomass and fishing mortality estimates.",
    figure_caption = "Comparison of spawning biomass (top) and fishing mortality (bottom) time series across sequential bridging steps.",
    figure_alt_text = "Two-panel line plot comparing spawning biomass and fishing mortality trajectories across sequential model bridging runs.") {
  if (!is.list(bridge_models) || length(bridge_models) < 2 || is.null(names(bridge_models))) {
    cli::cli_abort("{.var bridge_models} must be a named list of at least 2 standardized model output data frames.")
  }
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg ggplot2} is required to generate bridging comparison figures.")
  }
  if (!is.null(step_descriptions) && length(step_descriptions) != length(bridge_models)) {
    cli::cli_abort("{.var step_descriptions} must be NULL or have the same length as {.var bridge_models}.")
  }

  step_names <- names(bridge_models)
  if (is.null(step_descriptions)) {
    step_descriptions <- paste("Bridge step:", step_names)
  }

  ts_list <- list()
  summary_rows <- list()

  for (i in seq_along(bridge_models)) {
    mod_df <- bridge_models[[i]]
    mod_df$estimate <- suppressWarnings(as.numeric(mod_df$estimate))
    mod_df$year <- suppressWarnings(as.numeric(mod_df$year))

    # Filter aggregate time-series rows (not split by fleet/sex/season/age/area)
    factor_cols <- intersect(
      c("season", "fleet", "sex", "area", "growth_pattern", "subseason", "age"),
      colnames(mod_df)
    )
    mod_agg <- mod_df
    for (fc in factor_cols) {
      mod_agg <- mod_agg[is.na(mod_agg[[fc]]), , drop = FALSE]
    }

    is_time <- (!is.na(mod_agg$era) & tolower(mod_agg$era) == "time") |
      (!is.na(mod_agg$year) & is.na(mod_agg$era))
    time_rows <- mod_agg[is_time, , drop = FALSE]
    end_yr <- if (nrow(time_rows) > 0) max(time_rows$year, na.rm = TRUE) else NA_real_

    sb_rows <- time_rows[grepl("^spawning_biomass$", time_rows$label) & !is.na(time_rows$estimate), , drop = FALSE]
    sb_ts <- data.frame(
      step_order = rep(i, nrow(sb_rows)),
      Model = rep(step_names[i], nrow(sb_rows)),
      Quantity = rep("Spawning Biomass", nrow(sb_rows)),
      year = sb_rows$year,
      estimate = sb_rows$estimate,
      stringsAsFactors = FALSE
    )

    f_rows <- time_rows[grepl("^fishing_mortality$", time_rows$label) & !is.na(time_rows$estimate), , drop = FALSE]
    f_ts <- data.frame(
      step_order = rep(i, nrow(f_rows)),
      Model = rep(step_names[i], nrow(f_rows)),
      Quantity = rep("Fishing Mortality", nrow(f_rows)),
      year = f_rows$year,
      estimate = f_rows$estimate,
      stringsAsFactors = FALSE
    )

    ts_list[[i]] <- dplyr::bind_rows(sb_ts, f_ts)

    sb_end <- sb_ts$estimate[sb_ts$year == end_yr][1]
    f_end <- f_ts$estimate[f_ts$year == end_yr][1]

    summary_rows[[i]] <- data.frame(
      Step = i,
      Model = step_names[i],
      Description = step_descriptions[i],
      Terminal_Year = end_yr,
      Terminal_SB = round(sb_end, 1),
      Terminal_F = round(f_end, 3),
      stringsAsFactors = FALSE
    )
  }

  summary_df <- dplyr::bind_rows(summary_rows)
  ts_df <- dplyr::bind_rows(ts_list)
  ts_df$Model <- factor(ts_df$Model, levels = step_names)
  ts_df$Quantity <- factor(ts_df$Quantity, levels = c("Spawning Biomass", "Fishing Mortality"))

  summary_df[] <- lapply(summary_df, function(col) {
    if (all(is.na(col))) rep("-", length(col)) else ifelse(is.na(col), "-", as.character(col))
  })
  # Build gt summary table
  bridge_gt <- summary_df |>
    gt::gt() |>
    gt::cols_label(
      Step = "Step",
      Model = "Bridge Run",
      Description = "Change Description",
      Terminal_Year = "End Year",
      Terminal_SB = "Terminal SB",
      Terminal_F = "Terminal F"
    )

  # Build ggplot comparison figure
  bridge_plot <- ggplot2::ggplot(
    ts_df,
    ggplot2::aes(x = year, y = estimate, color = Model, linetype = Model)
  ) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::facet_wrap(~Quantity, ncol = 1, scales = "free_y") +
    ggplot2::labs(x = "Year", y = "Estimate", color = "Bridge Step", linetype = "Bridge Step") +
    ggplot2::theme_bw()

  tables_path <- fs::path(out_dir, "tables")
  figures_path <- fs::path(out_dir, "figures")
  if (!dir.exists(tables_path)) dir.create(tables_path, recursive = TRUE)
  if (!dir.exists(figures_path)) dir.create(figures_path, recursive = TRUE)

  rda <- list(
    table = bridge_gt,
    caption = table_caption
  )
  save(rda, file = fs::path(tables_path, "bridging_steps_table.rda"))
  table_rda_out <- rda

  rda <- list(
    figure = bridge_plot,
    caption = figure_caption,
    alt_text = figure_alt_text
  )
  save(rda, file = fs::path(figures_path, "bridging_comparison_figure.rda"))
  figure_rda_out <- rda

  invisible(list(
    table_rda = table_rda_out,
    figure_rda = figure_rda_out
  ))
}
