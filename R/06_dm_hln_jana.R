# R/06_dm_hln_jana.R
# Step 5: Conduct all DM-HLN comparisons across the pre-specified pairs.
# 
# Comparisons required by Section 5.6:
#   1. Each other model vs. 4Q average benchmark
#   2. Gap AR vs. AR(p) (changing-mean specification)
#   3. Phillips curve vs. Direct AR (contribution of unemployment)
#   4. Local level vs. AR(p) (changing inflation level)
#   5. VAR vs. AR(p) (contribution of additional variables)
#   6. Each forecast combination vs. individual model with lowest RMSE at that horizon

library(dplyr)
library(tibble)
library(tidyr)
library(forecast)

#' Compute combinations (Equal Weight and Inverse RMSE)
#'
#' @param results Tibble of model forecasts from run_harness()
#' @return Tibble containing component models plus "Equal weight" and "Inverse RMSE"
add_forecast_combinations <- function(results) {
  components <- c("AR(p)", "Direct AR", "Gap AR", "Fixed gap", "Phillips curve", "VAR", "Local level")
  available_components <- intersect(components, unique(results$model))

  if (length(available_components) < 2) {
    warning("Fewer than 2 component models available; returning original results.")
    return(results)
  }

  comp_res <- results |> filter(model %in% available_components)

  # 5.4.1 Equal-weight combination
  ew_res <- comp_res |>
    group_by(origin, h, target, actual) |>
    summarise(forecast = mean(forecast), .groups = "drop") |>
    mutate(model = "Equal weight", error = actual - forecast) |>
    select(model, origin, h, target, forecast, actual, error)

  # 5.4.2 Inverse-RMSE combination
  unique_origins <- sort(unique(comp_res$origin))
  horizons <- c(1L, 4L, 8L)
  ir_list <- list()

  for (i in seq_along(unique_origins)) {
    orig <- unique_origins[i]
    for (hh in horizons) {
      curr <- comp_res |> filter(origin == orig, h == hh)
      if (nrow(curr) == 0) next
      act <- curr$actual[1]
      tgt <- curr$target[1]

      # Errors available through origin (target <= origin)
      past_errors <- comp_res |> filter(h == hh, target <= orig)
      counts <- past_errors |>
        group_by(model) |>
        summarise(n = n(), rmse = sqrt(mean(error^2)), .groups = "drop")

      # Use equal weights if fewer than 8 past errors available for any component model
      if (nrow(counts) < length(available_components) || any(counts$n < 8)) {
        fc_ir <- mean(curr$forecast)
      } else {
        weights_df <- counts |>
          mutate(inv_rmse = 1 / rmse, w = inv_rmse / sum(inv_rmse))
        merged <- curr |> left_join(weights_df, by = "model")
        fc_ir <- sum(merged$forecast * merged$w)
      }

      ir_list[[length(ir_list) + 1]] <- tibble(
        model = "Inverse RMSE",
        origin = orig,
        h = hh,
        target = tgt,
        forecast = fc_ir,
        actual = act,
        error = act - fc_ir
      )
    }
  }

  ir_res <- bind_rows(ir_list)
  bind_rows(results, ew_res, ir_res)
}

#' Run course DM-HLN test for two models at a single horizon
#'
#' @param data Complete forecast results tibble
#' @param m1 Name of model 1
#' @param m2 Name of model 2
#' @param h Horizon (1, 4, or 8)
#' @return A 1-row tibble with comparison metrics and test results, or NULL if unavailable
run_dm_hln <- function(data, m1, m2, h) {
  # Verify both models exist in data
  if (!m1 %in% data$model || !m2 %in% data$model) {
    return(NULL)
  }

  d1 <- data |> filter(model == m1, h == !!h) |> select(origin, error1 = error)
  d2 <- data |> filter(model == m2, h == !!h) |> select(origin, error2 = error)

  # Match on common origins
  matched <- inner_join(d1, d2, by = "origin") |> arrange(origin)

  if (nrow(matched) < 3) {
    return(NULL)
  }

  test <- forecast::dm.test(
    e1 = matched$error1,
    e2 = matched$error2,
    h = h,
    power = 2,
    alternative = "two.sided",
    varestimator = "bartlett"
  )

  rmse1 <- sqrt(mean(matched$error1^2))
  rmse2 <- sqrt(mean(matched$error2^2))
  diff_rmse <- rmse1 - rmse2

  more_accurate <- if (rmse1 < rmse2) m1 else m2
  decision <- if (test$p.value < 0.05) "Reject H0 (Significant)" else "Do not reject H0"
  conclusion <- if (test$p.value < 0.05) {
    paste0(more_accurate, " significantly more accurate")
  } else {
    paste0("No significant difference (", more_accurate, " lower RMSE)")
  }

  tibble(
    Comparison = paste(m1, "vs", m2),
    h = as.integer(h),
    `RMSE(1)` = round(rmse1, 3),
    `RMSE(2)` = round(rmse2, 3),
    `RMSE diff` = round(diff_rmse, 3),
    `DM-HLN stat` = round(unname(test$statistic), 3),
    `p-value` = round(test$p.value, 4),
    Decision = decision,
    Conclusion = conclusion
  )
}

#' Generate all 6 Step 5 DM-HLN tables
#'
#' @param all_data Forecast results (with or without combinations)
#' @return A list of 6 tibbles corresponding to items 1 through 6
compute_all_dm_hln_tables <- function(all_data) {
  horizons <- c(1L, 4L, 8L)
  models_present <- unique(all_data$model)

  # 1. Each other model vs. 4Q average benchmark
  # Dynamically select only models that actually exist in all_data
  other_models <- setdiff(models_present, "4Q average")
  table1 <- bind_rows(lapply(horizons, function(hh) {
    bind_rows(lapply(other_models, function(m) run_dm_hln(all_data, m, "4Q average", hh)))
  }))

  # 2. Gap AR vs. AR(p)
  table2 <- if (all(c("Gap AR", "AR(p)") %in% models_present)) {
    bind_rows(lapply(horizons, function(hh) run_dm_hln(all_data, "Gap AR", "AR(p)", hh)))
  } else {
    tibble(Note = "Gap AR or AR(p) not available.")
  }

  # 3. Phillips curve vs. Direct AR
  table3 <- if (all(c("Phillips curve", "Direct AR") %in% models_present)) {
    bind_rows(lapply(horizons, function(hh) run_dm_hln(all_data, "Phillips curve", "Direct AR", hh)))
  } else {
    tibble(Note = "Phillips curve or Direct AR not available.")
  }

  # 4. Local level vs. AR(p)
  table4 <- if (all(c("Local level", "AR(p)") %in% models_present)) {
    bind_rows(lapply(horizons, function(hh) run_dm_hln(all_data, "Local level", "AR(p)", hh)))
  } else {
    tibble(Note = "Local level or AR(p) not available.")
  }

  # 5. VAR vs. AR(p)
  table5 <- if (all(c("VAR", "AR(p)") %in% models_present)) {
    bind_rows(lapply(horizons, function(hh) run_dm_hln(all_data, "VAR", "AR(p)", hh)))
  } else {
    tibble(Note = "VAR or AR(p) not available.")
  }

  # 6. Combinations vs. individual model with lowest RMSE at that horizon
  comb_present <- intersect(c("Equal weight", "Inverse RMSE"), models_present)
  table6 <- if (length(comb_present) > 0) {
    bind_rows(lapply(horizons, function(hh) {
      indiv_scores <- all_data |>
        filter(h == hh, !model %in% c("Equal weight", "Inverse RMSE")) |>
        group_by(model) |>
        summarise(rmse = sqrt(mean(error^2)), .groups = "drop") |>
        arrange(rmse)
      best_indiv <- indiv_scores$model[1]

      bind_rows(lapply(comb_present, function(comb_m) {
        run_dm_hln(all_data, comb_m, best_indiv, hh)
      }))
    }))
  } else {
    tibble(Note = "Combination models ('Equal weight', 'Inverse RMSE') not yet present in data.")
  }

  list(
    Table1_Benchmark   = table1,
    Table2_Gap_vs_AR   = table2,
    Table3_PC_vs_Direct = table3,
    Table4_LL_vs_AR    = table4,
    Table5_VAR_vs_AR   = table5,
    Table6_Comb_vs_Best = table6
  )
}
